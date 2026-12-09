(* Smoke tests for [Eio_fs_unix]: the barriers run against a real filesystem
   and surface errors as documented. Durability itself is not observable
   without cutting power; what is testable is that the barrier accepts the
   states a commit protocol hands it. *)

module Chaos = Eio_fs.Chaos
module Crash = Chaos.Crash
open Holder

let ( / ) = Eio.Path.( / )

let mentions ~needle haystack =
  let n = String.length needle and h = String.length haystack in
  let rec at i =
    i + n <= h && (String.equal (String.sub haystack i n) needle || at (i + 1))
  in
  at 0

let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)

(* The commit-protocol shape: write a temporary, fsync it, rename it into
   place, barrier the directory. Every step must succeed and the published
   file must read back whole. *)
let test_sync_dir_after_rename () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "f.tmp") "payload";
  Eio.Path.rename (dir / "f.tmp") (dir / "f");
  Eio_fs_unix.sync_dir dir;
  Alcotest.(check string)
    "published file whole after the barrier" "payload"
    (Eio.Path.load (dir / "f"))

(* The barrier is idempotent and accepts an empty directory. *)
let test_sync_dir_empty_and_repeated () =
  with_real_dir @@ fun dir ->
  Eio_fs_unix.sync_dir dir;
  Eio_fs_unix.sync_dir dir

(* ---- the barrier lands on the directory the caller holds ----

   [sync_dir] is handed an [Eio.Path.t]: a directory capability and a name
   resolved beneath it. Flattening that pair into a native string and opening
   the string from [/] hands the barrier to whatever the name resolves to at
   that instant. Eio says as much of the flattening itself -- [Path.native]
   "does not check for confinement (the resulting path might not be accessible
   via [t] itself)", and "if a directory was opened with [open_subtree] and
   later renamed, this might use the old name" -- and the last step of a commit
   protocol is exactly where that matters, since what a barrier reports durable
   has to be the directory whose entry was just renamed into place.

   Which inode an [fsync] reached is not observable from a program: nothing
   short of cutting power tells a barrier on one directory from a barrier on
   another. The resolution is observable, and these two cases pin it from both
   sides.

   Here the capability outlives the name. The directory is opened, then its
   name is taken away; the caller still holds the directory, so the barrier it
   asks for is the one that directory can give and there is nothing to fail. A
   barrier that re-resolves the name instead finds nothing under it and fails a
   publication that is already complete. *)
let test_sync_dir_barriers_the_held_directory () =
  with_real_dir @@ fun root ->
  Eio.Path.mkdir ~perm:0o700 (root / "d");
  Eio.Path.with_open_dir (root / "d") @@ fun d ->
  Eio.Path.rename (root / "d") (root / "moved");
  Eio_fs_unix.sync_dir d

(* And here the name outlives the directory, which is the shape that costs a
   publication rather than merely failing one. The store is moved aside and a
   link to a directory of the adversary's own left under its name: re-resolving
   the name follows the link, fsyncs a directory the caller never named, and
   returns, so the caller is told its rename reached stable storage while
   nothing of its own was flushed at all. Resolving through the capability
   refuses the link, its target being outside the tree the capability names, so
   the caller learns rather than being handed a barrier it did not get. *)
let test_sync_dir_refuses_a_name_a_link_took () =
  with_real_dir @@ fun root ->
  Eio.Path.mkdir ~perm:0o700 (root / "tree");
  Eio.Path.mkdir ~perm:0o700 (root / "elsewhere");
  Eio.Path.with_open_dir (root / "tree") @@ fun tree ->
  Eio.Path.mkdir ~perm:0o700 (tree / "store");
  (* The adversary writes this directory: the store goes aside and a link to a
     directory of their own takes its name. *)
  Eio.Path.rename (tree / "store") (tree / "moved");
  Eio.Path.symlink
    ~link_to:(Eio.Path.native_exn (root / "elsewhere"))
    (tree / "store");
  match Eio_fs_unix.sync_dir (tree / "store") with
  | () ->
      Alcotest.fail
        "the barrier reported a directory the caller never named durable"
  | exception (Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied _), _) as e) ->
      Alcotest.(check bool)
        "the refusal names the directory it was asked to barrier" true
        (mentions ~needle:"store" (Printexc.to_string e))

(* The barrier runs on a fiber that shares its domain with every other fiber of
   the program: a server publishes while it serves. So the open and the fsync
   belong on a system thread, not on the fiber's own thread -- an inline pair
   holds the domain's scheduler inside the C call for the whole barrier, which
   on Darwin is F_FULLFSYNC, through to the platter and the slowest call the
   process makes. Here one fiber issues a run of barriers while a sibling
   counts its own turns; the sibling gets none at all while the pair runs
   inline. The sibling spins for as long as the barriers take, so the run is
   short: a directory fsync can take 100 ms (an ext4 on a loop device), and
   the count separates the two shapes at any length. *)
let test_sync_dir_lets_a_sibling_fiber_run () =
  with_real_dir @@ fun dir ->
  (* One turn every other barrier is a floor the fixed shape clears with room
     to spare -- it suspends once per barrier -- and the inline pair cannot
     reach at all, having no suspension point between the first barrier and
     the last. ([/] is [Eio.Path.( / )] here, so the floor is spelt out.) *)
  let barriers = 10 in
  let floor = 5 in
  let started = ref false in
  let finished = ref false in
  let turns = ref 0 in
  Eio.Fiber.both
    (fun () ->
      started := true;
      for _ = 1 to barriers do
        Eio_fs_unix.sync_dir dir
      done;
      finished := true)
    (fun () ->
      while not !started do
        Eio.Fiber.yield ()
      done;
      while not !finished do
        incr turns;
        Eio.Fiber.yield ()
      done);
  if !turns < floor then
    Alcotest.failf "sibling fiber ran %d times during %d barriers, wanted %d"
      !turns barriers floor

(* full_fsync accepts a regular file descriptor, including a read-only one. *)
let test_full_fsync_file () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "f") "x";
  let path = Eio.Path.native_exn (dir / "f") in
  let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () -> Eio_fs_unix.full_fsync fd)

(* full_fsync pushes a real file's data to stable storage and surfaces the OS
   error on a dead descriptor -- on Darwin this exercises the F_FULLFSYNC path
   (and its fsync fallback), elsewhere plain fsync. Power-cut durability
   itself is not unit-testable; what is pinned here is that the barrier is
   issued on the right descriptor and failures are not swallowed. *)
let test_full_fsync_surfaces_errors () =
  let path = Filename.temp_file "eio-fs-fullfsync" ".dat" in
  let fd = Unix.openfile path [ Unix.O_WRONLY ] 0o644 in
  let written = Unix.write_substring fd "durable bytes" 0 13 in
  Alcotest.(check int) "wrote the payload" 13 written;
  Eio_fs_unix.full_fsync fd;
  Unix.close fd;
  Sys.remove path;
  match Eio_fs_unix.full_fsync fd with
  | () -> Alcotest.fail "full_fsync accepted a closed descriptor"
  | exception Unix.Unix_error (Unix.EBADF, _, _) -> ()

(* ---- the file barrier asks the registration before the descriptor ----

   A wrapper that models power loss hands out the base's own descriptor, so a
   store can take a record lock on the file it is publishing or hand it to a
   launcher. That descriptor is the operations the operating system offers on
   an open file and not a second way past the wrapper: an fsync issued on it
   is a barrier the wrapper never saw, so the model records none and drops the
   bytes at the cut while the store was told they were durable. Reaching for
   the descriptor before asking the registration is therefore not a shortcut
   to the strongest barrier, it is the defect.

   Which descriptor an fsync reached is no more observable from a program than
   which inode a directory barrier reached, so the ordering is pinned the way
   it can be: this file carries a descriptor of this process that is already
   closed, which [Eio_unix.Fd.use_exn] refuses. Reaching for it raises, and
   answering elsewhere returns, so the same file tells both halves of the
   dispatch apart depending on whether it registers [File_sync]. *)
module Registered_file = struct
  type t = {
    base : Eio.File.rw_ty Eio.Resource.t;
    fd : Eio_unix.Fd.t;
    calls : int ref;
  }

  let read_methods = []
  let single_read t buf = Eio.Flow.single_read t.base buf
  let pread t ~file_offset bufs = Eio.File.pread t.base ~file_offset bufs
  let stat t = Eio.File.stat t.base
  let seek t off cmd = Eio.File.seek t.base off cmd
  let close t = Eio.Resource.close t.base
  let single_write t bufs = Eio.Flow.single_write t.base bufs
  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src

  let pwrite t ~file_offset bufs =
    Eio.File.pwrite_single t.base ~file_offset bufs

  let sync t = Eio.File.sync t.base
  let truncate t len = Eio.File.truncate t.base len
end

let registered_file ~sw ~register base =
  let fd =
    Eio_unix.Fd.of_unix ~sw ~close_unix:true
      (Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0)
  in
  Eio_unix.Fd.close fd;
  let state = Registered_file.{ base; fd; calls = ref 0 } in
  let registration =
    if register then
      [
        Eio.Resource.H
          (Eio_fs_sync.File_sync, fun (t : Registered_file.t) -> incr t.calls);
      ]
    else []
  in
  let file : Eio.File.rw_ty Eio.Resource.t =
    Eio.Resource.T
      ( state,
        Eio.Resource.handler
          (registration
          @ [
              Eio.Resource.H
                (Eio_unix.Resource.T, fun (t : Registered_file.t) -> t.fd);
            ]
          @ Eio.Resource.bindings (Eio.File.Pi.rw (module Registered_file))) )
  in
  (file, state)

let test_sync_file_asks_the_registration_before_the_descriptor () =
  with_real_dir @@ fun dir ->
  Eio.Switch.run @@ fun sw ->
  let base = Eio.Path.open_out ~sw ~create:(`If_missing 0o644) (dir / "f") in
  let file, state = registered_file ~sw ~register:true base in
  Alcotest.(check bool)
    "the file carries a descriptor for the barrier to find" true
    (Option.is_some (Eio_unix.Resource.fd_opt file));
  (* A raise here means the barrier reached past the registration for the
     descriptor. *)
  Eio_fs_unix.sync_file file;
  Alcotest.(check int)
    "the registration answered the barrier" 1
    !(state.Registered_file.calls)

(* The other half, and the reason this entry point exists at all rather than
   deferring to the portable one. A file that registers no barrier is where the
   platform's own belongs: on Darwin F_FULLFSYNC, through to the platter, where
   the file's own sync stops at the drive's cache. That the descriptor is
   reached for is what the same closed descriptor says here, from the other
   side -- the barrier must raise. The portable barrier over the same file is
   what says the raise can only be the descriptor: it takes the file's own
   sync, which succeeds. So an implementation that quietly deferred to the
   portable route -- the durability guarantee traded away for a greener suite
   -- returns here where this one raises. *)
let test_sync_file_takes_the_descriptor_when_nothing_is_registered () =
  with_real_dir @@ fun dir ->
  Eio.Switch.run @@ fun sw ->
  let base = Eio.Path.open_out ~sw ~create:(`If_missing 0o644) (dir / "f") in
  let file, _ = registered_file ~sw ~register:false base in
  Eio_fs_sync.sync_file file;
  match Eio_fs_unix.sync_file file with
  | () ->
      Alcotest.fail
        "the barrier skipped the descriptor of a file that registers none"
  | exception Invalid_argument _ -> ()

(* The same ordering in the shape a store publishes in, over the real
   filesystem it runs on. The crash wrapper's file carries the host's own
   descriptor, so a barrier that reached for it would be a real F_FULLFSYNC
   the model never recorded -- and [Drop_unsynced] would then drop the image
   bytes the store was told had reached the platter.

   Two files take the same cut, and only one is barriered. The unbarriered one
   is the control: it says the model still drops what no barrier covered, so
   the barriered one surviving is the barrier being seen and not the model
   having gone soft. Both entries are committed, the names being the metadata
   journal's business, so what differs between the two is the data barrier
   alone. *)
let test_sync_file_under_the_crash_model_survives_the_cut () =
  with_real_dir @@ fun dir ->
  let ctl = Crash.v ~policy:Crash.Drop_unsynced () in
  let wdir = Crash.wrap ctl dir in
  let write ~barrier name payload =
    Eio.Switch.run @@ fun sw ->
    let file =
      Eio.Path.open_out ~sw ~create:(`If_missing 0o644) (wdir / name)
    in
    Alcotest.(check bool)
      "the wrapped file carries the host descriptor" true
      (Option.is_some (Eio_unix.Resource.fd_opt file));
    Eio.Flow.copy_string payload file;
    if barrier then Eio_fs_unix.sync_file file
  in
  write ~barrier:true "barriered" "payload";
  write ~barrier:false "unbarriered" "payload";
  Eio_fs_unix.sync_dir wdir;
  let post = Crash.post_crash ctl in
  Alcotest.(check string)
    "the barriered bytes survived the cut" "payload"
    (Eio.Path.load (post / "barriered"));
  Alcotest.(check string)
    "and the unbarriered bytes did not" ""
    (Eio.Path.load (post / "unbarriered"))

(* A plain POSIX file registers nothing, so the barrier is its descriptor's
   own -- F_FULLFSYNC on Darwin. Power-cut durability is not unit-testable;
   what is pinned here is that the barrier is issued and the file reads back
   whole after it, the file half of [test_sync_dir_after_rename]. *)
let test_sync_file_on_a_plain_posix_file () =
  with_real_dir @@ fun dir ->
  Eio.Switch.run (fun sw ->
      let file =
        Eio.Path.open_out ~sw ~create:(`If_missing 0o644) (dir / "f")
      in
      Eio.Flow.copy_string "payload" file;
      Eio_fs_unix.sync_file file);
  Alcotest.(check string)
    "the file reads back whole after its barrier" "payload"
    (Eio.Path.load (dir / "f"))

(* clonefile(2) on Darwin: the directory and everything under it, the files'
   bytes and modes, a symbolic link kept a link; the clone is a copy, so
   writing to it leaves the source alone; a destination that exists is an
   error. Elsewhere there is no clone, and nothing is written. *)
let test_clone_tree () =
  with_real_dir @@ fun dir ->
  let src = Eio.Path.(dir / "src") and dst = Eio.Path.(dir / "dst") in
  Eio.Path.mkdirs ~perm:0o755 Eio.Path.(src / "sub");
  Eio.Path.save ~create:(`Exclusive 0o755) Eio.Path.(src / "sub" / "run") "x";
  Eio.Path.save ~create:(`Exclusive 0o644) Eio.Path.(src / "data") "bytes";
  Eio.Path.symlink ~link_to:"sub/run" Eio.Path.(src / "link");
  let darwin =
    let ic = Unix.open_process_in "uname -s" in
    let os = In_channel.input_all ic in
    ignore (Unix.close_process_in ic);
    String.trim os = "Darwin"
  in
  match Eio_fs_unix.clone_tree src dst with
  | false ->
      Alcotest.(check bool) "not on Darwin" false darwin;
      Alcotest.(check bool)
        "nothing written" true
        (Eio.Path.kind ~follow:false dst = `Not_found)
  | true ->
      Alcotest.(check string)
        "a file" "bytes"
        (Eio.Path.load Eio.Path.(dst / "data"));
      Alcotest.(check int)
        "its mode" 0o755
        ((Eio.Path.stat ~follow:false Eio.Path.(dst / "sub" / "run")).perm
       land 0o777);
      Alcotest.(check string)
        "a link" "sub/run"
        (Eio.Path.read_link Eio.Path.(dst / "link"));
      Eio.Path.save ~create:(`Or_truncate 0o644) Eio.Path.(dst / "data") "other";
      Alcotest.(check string)
        "the source keeps its bytes" "bytes"
        (Eio.Path.load Eio.Path.(src / "data"));
      Alcotest.(check bool)
        "a destination that exists" true
        (match Eio_fs_unix.clone_tree src dst with
        | _ -> false
        | exception Unix.Unix_error (Unix.EEXIST, _, _) -> true)

(* clone_trees clones several directories of one tree into another, the
   directories above each made, all or none: a name the source lacks, after
   one that cloned, leaves nothing cloned. Elsewhere than Darwin nothing
   clones and nothing is written. *)
let test_clone_trees () =
  with_real_dir @@ fun dir ->
  let src = Eio.Path.(dir / "src") and dst = Eio.Path.(dir / "dst") in
  Eio.Path.mkdirs ~perm:0o755 Eio.Path.(src / "_build" / "default");
  Eio.Path.save ~create:(`Exclusive 0o644)
    Eio.Path.(src / "_build" / "default" / "f")
    "built";
  Eio.Path.mkdirs ~perm:0o755 Eio.Path.(src / ".lake");
  Eio.Path.mkdirs ~perm:0o755 dst;
  let gone p = Eio.Path.kind ~follow:false p = `Not_found in
  let both = Eio_fs_unix.clone_trees src dst [ "_build/default"; ".lake" ] in
  if both then
    Alcotest.(check string)
      "a nested directory cloned" "built"
      (Eio.Path.load Eio.Path.(dst / "_build" / "default" / "f"))
  else
    Alcotest.(check bool)
      "nothing cloned" true
      (gone Eio.Path.(dst / "_build" / "default")
      && gone Eio.Path.(dst / ".lake"));
  let dst' = Eio.Path.(dir / "dst2") in
  Eio.Path.mkdirs ~perm:0o755 dst';
  Alcotest.(check bool)
    "a missing name clones none" false
    (Eio_fs_unix.clone_trees src dst' [ ".lake"; "missing" ]);
  Alcotest.(check bool)
    "the one cloned before it is removed" true
    (gone Eio.Path.(dst' / ".lake"))

(* remove_tree removes a whole tree: with [~grant] a directory its owner can
   neither read nor search is granted first, and a symbolic link is removed,
   never followed. Three files of five bytes, a link and three directories are
   seven entries, and 15 bytes and the link's target. A path that does not exist
   removes nothing. *)
let test_remove_tree () =
  with_real_dir @@ fun dir ->
  let tree = Eio.Path.(dir / "tree") and kept = Eio.Path.(dir / "kept") in
  Eio.Path.mkdirs ~perm:0o755 Eio.Path.(tree / "a" / "b");
  Eio.Path.mkdir ~perm:0o755 kept;
  Eio.Path.save ~create:(`Exclusive 0o644) Eio.Path.(kept / "f") "kept!";
  List.iter
    (fun p -> Eio.Path.save ~create:(`Exclusive 0o444) p "bytes")
    Eio.Path.[ tree / "f"; tree / "a" / "f"; tree / "a" / "b" / "f" ];
  Eio.Path.symlink ~link_to:(snd kept) Eio.Path.(tree / "a" / "link");
  Eio.Path.chmod ~follow:false ~perm:0o000 Eio.Path.(tree / "a" / "b");
  Eio.Path.chmod ~follow:false ~perm:0o500 Eio.Path.(tree / "a");
  let r = Eio_fs_unix.remove_tree ~grant:true tree in
  Alcotest.(check (list string)) "nothing refused" [] r.refused;
  Alcotest.(check (pair int int))
    "every entry and byte"
    (7, 15 + String.length (snd kept))
    (r.entries, r.bytes);
  Alcotest.(check bool)
    "nothing left" true
    (Eio.Path.kind ~follow:false tree = `Not_found);
  Alcotest.(check string)
    "the link's target stays" "kept!"
    (Eio.Path.load Eio.Path.(kept / "f"));
  let again = Eio_fs_unix.remove_tree tree in
  Alcotest.(check (pair int (list string)))
    "a path that does not exist" (0, [])
    (again.entries, again.refused)

let test_empty_tree () =
  with_real_dir @@ fun dir ->
  let tree = Eio.Path.(dir / "tree") and link = Eio.Path.(dir / "link") in
  Eio.Path.mkdir ~perm:0o700 tree;
  Eio.Path.save ~create:(`Exclusive 0o400) Eio.Path.(tree / "file") "bytes";
  Eio.Path.symlink ~link_to:(snd tree) link;
  let refused = Eio_fs_unix.remove_tree ~keep_root:true link in
  Alcotest.(check int) "a link root is refused" 1 (List.length refused.refused);
  Alcotest.(check bool)
    "the link stays" true
    (Eio.Path.kind ~follow:false link = `Symbolic_link);
  Alcotest.(check string)
    "the link's target stays unchanged" "bytes"
    (Eio.Path.load Eio.Path.(tree / "file"));
  Eio.Path.chmod ~follow:false ~perm:0o000 tree;
  let emptied = Eio_fs_unix.remove_tree ~keep_root:true ~grant:true tree in
  Alcotest.(check (pair int (list string)))
    "only the child is removed" (1, [])
    (emptied.entries, emptied.refused);
  Alcotest.(check (list string))
    "the directory stays empty" [] (Eio.Path.read_dir tree)

(* A refusal names the path and stops what stands above it, with [last], and
   no other directory: a read-only directory keeps its file, the root keeps
   [last], and the sibling goes. The next call, granting, removes the rest. A
   removal that goes on past a refusal loses [last], which a worktree's [.git]
   is, and one that stops at the first leaves the sibling. *)
let test_remove_tree_refused () =
  with_real_dir @@ fun dir ->
  let tree = Eio.Path.(dir / "tree") in
  let shut = Eio.Path.(tree / "shut") and open_ = Eio.Path.(tree / "open") in
  Eio.Path.mkdirs ~perm:0o755 shut;
  Eio.Path.mkdirs ~perm:0o755 open_;
  List.iter
    (fun p -> Eio.Path.save ~create:(`Exclusive 0o644) p "bytes")
    Eio.Path.[ shut / "f"; open_ / "f"; tree / "last" ];
  Eio.Path.chmod ~follow:false ~perm:0o500 shut;
  let r = Eio_fs_unix.remove_tree ~last:"last" tree in
  Alcotest.(check int) "one refusal" 1 (List.length r.refused);
  Alcotest.(check bool)
    "it names the file refused" true
    (String.ends_with ~suffix:"Permission denied" (List.hd r.refused));
  Alcotest.(check (pair int int))
    "the sibling, counted" (2, 5) (r.entries, r.bytes);
  Alcotest.(check string)
    "last stays" "bytes"
    (Eio.Path.load Eio.Path.(tree / "last"));
  let rest = Eio_fs_unix.remove_tree ~grant:true ~last:"last" tree in
  Alcotest.(check (pair int (list string)))
    "the rest goes" (4, [])
    (rest.entries, rest.refused);
  Alcotest.(check bool)
    "nothing left" true
    (Eio.Path.kind ~follow:false tree = `Not_found)

(* remove_tree_exn raises a refusal as a Failure naming every path refused,
   each with its reason, and is done when nothing is refused, a path that does
   not exist among them. Two read-only directories refuse a file each: a
   Failure that kept only the first refusal, or one raised for an absent path,
   is red here. *)
let test_remove_tree_exn () =
  with_real_dir @@ fun dir ->
  let tree = Eio.Path.(dir / "tree") in
  let a = Eio.Path.(tree / "a") and b = Eio.Path.(tree / "b") in
  Eio.Path.mkdirs ~perm:0o755 a;
  Eio.Path.mkdirs ~perm:0o755 b;
  List.iter
    (fun p -> Eio.Path.save ~create:(`Exclusive 0o644) p "bytes")
    Eio.Path.[ a / "f"; b / "f" ];
  Eio.Path.chmod ~follow:false ~perm:0o500 a;
  Eio.Path.chmod ~follow:false ~perm:0o500 b;
  let raised =
    match Eio_fs_unix.remove_tree_exn tree with
    | () -> None
    | exception Failure why -> Some why
  in
  Eio_fs_unix.remove_tree_exn ~grant:true tree;
  Alcotest.(check bool)
    "nothing left" true
    (Eio.Path.kind ~follow:false tree = `Not_found);
  Eio_fs_unix.remove_tree_exn tree;
  match raised with
  | None -> Alcotest.fail "two refusals raised nothing"
  | Some why ->
      let refused = String.split_on_char ';' why in
      Alcotest.(check int) "each refusal named" 2 (List.length refused);
      List.iter
        (fun r ->
          Alcotest.(check bool)
            (Fmt.str "%S gives its reason" r)
            true
            (String.ends_with ~suffix:"Permission denied" r))
        refused

(* The hops a removal makes follow its directories, not its files: a directory
   of 1,000 files costs what one of 100 does. One hop per entry is the cost of
   the tree Eio.Path walks, a minute for a worktree under load. *)
let test_remove_tree_hops () =
  with_real_dir @@ fun dir ->
  let hops n =
    let tree = Eio.Path.(dir / Fmt.str "tree-%d" n) in
    Eio.Path.mkdir ~perm:0o755 tree;
    for i = 1 to n do
      Eio.Path.save ~create:(`Exclusive 0o644)
        Eio.Path.(tree / string_of_int i)
        "x"
    done;
    let before = Eio_fs_unix.Batch.hops () in
    let r = Eio_fs_unix.remove_tree tree in
    Alcotest.(check (pair int (list string)))
      "every entry"
      (n + 1, [])
      (r.entries, r.refused);
    Eio_fs_unix.Batch.hops () - before
  in
  let small = hops 100 in
  Alcotest.(check int) "the hops of 1,000 files, as of 100" small (hops 1000)

(* A cancellation ends a removal at its next hop and leaves the rest: the
   reap's stop lands within a directory's entries, where a removal made in one
   hop would run to the tree's end, since a system thread under way is never
   cancelled. *)
let test_remove_tree_cancelled () =
  with_real_dir @@ fun dir ->
  let tree = Eio.Path.(dir / "tree") in
  Eio.Path.mkdir ~perm:0o755 tree;
  for i = 1 to 50 do
    let d = Eio.Path.(tree / string_of_int i) in
    Eio.Path.mkdir ~perm:0o755 d;
    Eio.Path.save ~create:(`Exclusive 0o644) Eio.Path.(d / "f") "x"
  done;
  let before = Eio_fs_unix.Batch.hops () in
  let ended =
    Eio.Fiber.first
      (fun () ->
        ignore (Eio_fs_unix.remove_tree tree);
        `Whole)
      (fun () ->
        while Eio_fs_unix.Batch.hops () = before do
          Eio.Fiber.yield ()
        done;
        `Stopped)
  in
  Alcotest.(check bool) "the stop ended it" true (ended = `Stopped);
  Alcotest.(check bool) "the rest stands" true (Eio.Path.read_dir tree <> [])

let test_statvfs_reports_raw_block_capacity () =
  with_real_dir @@ fun dir ->
  let usage = Eio_fs_unix.statvfs dir in
  Alcotest.(check bool)
    "filesystem block size is positive" true
    (Int64.compare usage.block_size 0L > 0);
  Alcotest.(check bool)
    "filesystem has blocks" true
    (Int64.compare usage.total_blocks 0L > 0);
  Alcotest.(check bool)
    "available blocks do not exceed total" true
    (Int64.compare usage.available_blocks usage.total_blocks <= 0);
  (* The order available <= free <= total says each field came from its own
     struct member. On a filesystem that keeps no reserve for the privileged
     user, free and available are equal, so this case cannot tell those two
     apart there. *)
  Alcotest.(check bool)
    "free blocks are at least the available ones" true
    (Int64.compare usage.free_blocks usage.available_blocks >= 0);
  Alcotest.(check bool)
    "free blocks do not exceed total" true
    (Int64.compare usage.free_blocks usage.total_blocks <= 0)

(* ---- positioned reads ---- *)

(* POSIX pread: the bytes at the offset asked, the count read, 0 at the end of
   the file, and the descriptor's own offset where it was. A pread written as a
   seek and a read passes the first three and fails the last. [pread_cached]
   keeps the same contract with the runtime lock held. *)
let pread_leaves_the_offset name pread () =
  with_real_dir_env @@ fun _env dir ->
  let path = Eio.Path.native_exn (dir / "pread.bin") in
  let fd = Unix.openfile path [ Unix.O_RDWR; Unix.O_CREAT ] 0o600 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  let text = "0123456789abcdef" in
  let n = Unix.write_substring fd text 0 (String.length text) in
  Alcotest.(check int) "the whole text was written" (String.length text) n;
  ignore (Unix.lseek fd 3 Unix.SEEK_SET : int);
  let buf = Bytes.make 8 '.' in
  let got = pread fd ~file_offset:10 buf ~pos:2 ~len:4 in
  Alcotest.(check int) "four bytes read" 4 got;
  Alcotest.(check string)
    "the bytes at offset 10, at pos 2" "..abcd.." (Bytes.to_string buf);
  Alcotest.(check int)
    "the descriptor's offset is untouched" 3
    (Unix.lseek fd 0 Unix.SEEK_CUR);
  let got = pread fd ~file_offset:14 buf ~pos:0 ~len:8 in
  Alcotest.(check int) "a read across the end takes what is there" 2 got;
  Alcotest.(check int)
    "a read at the end is 0" 0
    (pread fd ~file_offset:16 buf ~pos:0 ~len:8);
  Alcotest.check_raises "a range past the buffer is refused"
    (Invalid_argument ("Eio_fs_unix." ^ name))
    (fun () -> ignore (pread fd ~file_offset:0 buf ~pos:6 ~len:4 : int))

(* A read longer than the 65536 bytes [pread_cached] reads with the lock held
   is {!Eio_fs_unix.pread}'s, which takes at most 65536 bytes a call: the count
   says so, and the bytes are the file's. A read that kept the lock past the
   bound would answer 70000. *)
let test_pread_cached_bound () =
  with_real_dir_env @@ fun _env dir ->
  let path = Eio.Path.native_exn (dir / "pread_long.bin") in
  let fd = Unix.openfile path [ Unix.O_RDWR; Unix.O_CREAT ] 0o600 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  let text = String.init 70000 (fun i -> Char.chr (i mod 251)) in
  let n = Unix.write_substring fd text 0 (String.length text) in
  Alcotest.(check int) "the whole text was written" (String.length text) n;
  let buf = Bytes.make 70000 '.' in
  let got = Eio_fs_unix.pread_cached fd ~file_offset:0 buf ~pos:0 ~len:70000 in
  Alcotest.(check int) "one call reads 65536 bytes" 65536 got;
  Alcotest.(check string)
    "they are the file's" (String.sub text 0 65536)
    (Bytes.sub_string buf 0 65536)

(* POSIX pwrite: the bytes of the span asked land at the offset asked, the
   count written, and the descriptor's own offset where it was. A pwrite
   written as a seek and a write passes the first two and fails the last. *)
let test_pwrite_leaves_the_offset () =
  with_real_dir_env @@ fun _env dir ->
  let path = Eio.Path.native_exn (dir / "pwrite.bin") in
  let fd = Unix.openfile path [ Unix.O_RDWR; Unix.O_CREAT ] 0o600 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  let text = "0123456789abcdef" in
  let n = Unix.write_substring fd text 0 (String.length text) in
  Alcotest.(check int) "the whole text was written" (String.length text) n;
  ignore (Unix.lseek fd 3 Unix.SEEK_SET : int);
  let got = Eio_fs_unix.pwrite fd ~file_offset:10 "..WXYZ.." ~pos:2 ~len:4 in
  Alcotest.(check int) "four bytes written" 4 got;
  Alcotest.(check int)
    "the descriptor's offset is untouched" 3
    (Unix.lseek fd 0 Unix.SEEK_CUR);
  let got = Eio_fs_unix.pwrite fd ~file_offset:18 "!" ~pos:0 ~len:1 in
  Alcotest.(check int) "a write past the end extends the file" 1 got;
  let buf = Bytes.make 19 '.' in
  Alcotest.(check int)
    "the file reads back" 19
    (Eio_fs_unix.pread fd ~file_offset:0 buf ~pos:0 ~len:19);
  Alcotest.(check string)
    "the span at offset 10, the gap as zeros" "0123456789WXYZef\000\000!"
    (Bytes.to_string buf);
  Alcotest.check_raises "a range past the buffer is refused"
    (Invalid_argument "Eio_fs_unix.pwrite") (fun () ->
      ignore (Eio_fs_unix.pwrite fd ~file_offset:0 "abc" ~pos:2 ~len:2 : int))

(* ---- the sparse map ----

   A file with a hole in it, built by writing at two offsets far enough apart
   that no filesystem allocates the span between them. Every assertion below
   is about a granularity the filesystem chooses, so none of them names a byte
   count: what is asserted is the ORDER of the answers and which of them
   exist. *)

(* Far enough apart that every filesystem this runs on leaves the span between
   the two writes unallocated, said in bytes rather than blocks since a
   filesystem may allocate a gap rather than leave a hole. Every case that
   needs the hole asserts it is there rather than assuming it. *)
let hole_span = 64 * 1024 * 1024

let with_sparse_file fn =
  with_real_dir_env @@ fun env dir ->
  let path = Eio.Path.native_exn (dir / "sparse.bin") in
  let fd = Unix.openfile path [ Unix.O_RDWR; Unix.O_CREAT ] 0o600 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  let block = Bytes.make 4096 'x' in
  let write_at off =
    ignore (Unix.LargeFile.lseek fd (Int64.of_int off) Unix.SEEK_SET : int64);
    let n = Unix.write fd block 0 (Bytes.length block) in
    Alcotest.(check int) "the whole block was written" (Bytes.length block) n
  in
  write_at 0;
  write_at hole_span;
  Unix.fsync fd;
  let size = Int64.of_int (hole_span + Bytes.length block) in
  fn env fd ~size

let some name = function
  | Some v -> v
  | None -> Alcotest.failf "%s answered None" name

(* The offset the file's one hole starts at, asserted to be a real hole rather
   than the end of the file: a filesystem that allocated the span would answer
   the size here, and every case that walks the hole would then be walking
   nothing. *)
let hole_start fd ~size =
  let start = some "seek_hole 0" (Eio_fs_unix.seek_hole fd 0L) in
  Alcotest.(check bool)
    "the filesystem left a hole between the two writes" true
    (Int64.compare start 0L > 0 && Int64.compare start size < 0);
  start

let test_seek_data_and_hole_walk_the_file () =
  with_sparse_file @@ fun _env fd ~size ->
  let first_data = some "seek_data 0" (Eio_fs_unix.seek_data fd 0L) in
  Alcotest.(check int64) "data starts at the first byte" 0L first_data;
  let first_hole = hole_start fd ~size in
  Alcotest.(check bool)
    "the hole starts at or before the second write" true
    (Int64.compare first_hole (Int64.of_int hole_span) <= 0);
  let second_data =
    some "seek_data in the hole" (Eio_fs_unix.seek_data fd first_hole)
  in
  Alcotest.(check bool)
    "the next data starts at or before the second write" true
    (Int64.compare second_data first_hole > 0
    && Int64.compare second_data (Int64.of_int hole_span) <= 0);
  (* Past the last byte there is no next answer, and that is an answer rather
     than an error. *)
  Alcotest.(check bool)
    "no data past the end" true
    (Option.is_none (Eio_fs_unix.seek_data fd size));
  Alcotest.(check bool)
    "no hole past the end" true
    (Option.is_none (Eio_fs_unix.seek_hole fd size))

let test_extents_report_the_physical_map () =
  with_sparse_file @@ fun _env fd ~size:_ ->
  let es = Eio_fs_unix.extents fd ~offset:0L ~length:4096L ~max:16 in
  Alcotest.(check bool) "the first block is backed" true (es <> []);
  let e = List.hd es in
  Alcotest.(check int64) "the first extent starts where asked" 0L e.logical;
  Alcotest.(check bool)
    "the extent has length" true
    (Int64.compare e.length 0L > 0);
  Alcotest.(check bool)
    "the extent does not run past the range asked about" true
    (Int64.compare (Int64.add e.logical e.length) 4096L <= 0);
  (* The answers are in increasing logical order and do not overlap. *)
  ignore
    (List.fold_left
       (fun previous (e : Eio_fs_unix.extent) ->
         Alcotest.(check bool)
           "extents come back in increasing logical order" true
           (Int64.compare e.logical previous >= 0);
         Int64.add e.logical e.length)
       0L es
      : int64)

(* lseek(2) leaves a filesystem free to call a hole data, and XFS does so over
   a copy-on-write preallocation whose pages are cached, so a range the hole
   map calls data can hold a hole. An answer that ended there would leave its
   caller no way past it. *)
let test_extents_step_past_a_hole () =
  with_sparse_file @@ fun _env fd ~size ->
  (* Inside the hole nothing is allocated, so there is nothing to say: the
     Darwin call SUCCEEDS over a hole and reports a device offset of -1 with
     the hole's own length, so a binding that reads the length alone counts
     holes as physical pieces. *)
  let start = hole_start fd ~size in
  let es = Eio_fs_unix.extents fd ~offset:start ~length:4096L ~max:16 in
  Alcotest.(check int) "no extents inside a hole" 0 (List.length es);
  (* A range that spans the hole is answered on both sides of it, and nothing
     it reports lies in the hole. *)
  let next = some "seek_data in the hole" (Eio_fs_unix.seek_data fd start) in
  let es = Eio_fs_unix.extents fd ~offset:0L ~length:size ~max:64 in
  let before, after =
    List.partition
      (fun (e : Eio_fs_unix.extent) ->
        Int64.compare (Int64.add e.logical e.length) start <= 0)
      es
  in
  Alcotest.(check bool) "the data before the hole is placed" true (before <> []);
  Alcotest.(check bool) "the data after the hole is placed" true (after <> []);
  List.iter
    (fun (e : Eio_fs_unix.extent) ->
      Alcotest.(check bool)
        "nothing after the hole's start lies in it" true
        (Int64.compare e.logical next >= 0);
      Alcotest.(check bool)
        "every extent has a device address" true
        (Int64.compare e.physical 0L >= 0))
    after;
  let last = List.nth es (List.length es - 1) in
  Alcotest.(check int64)
    "the answer reaches the end of the file" size
    (Int64.add last.logical last.length)

let test_extents_honour_max () =
  with_sparse_file @@ fun _env fd ~size ->
  let es = Eio_fs_unix.extents fd ~offset:0L ~length:size ~max:1 in
  Alcotest.(check bool)
    "at most one extent when one was asked for" true
    (List.length es <= 1)

let test_extents_refuse_a_batch_they_cannot_hold () =
  with_sparse_file @@ fun _env fd ~size:_ ->
  let refuses name f =
    match f () with
    | (_ : Eio_fs_unix.extent list) -> Alcotest.failf "%s was accepted" name
    | exception Invalid_argument _ -> ()
  in
  refuses "max 0" (fun () ->
      Eio_fs_unix.extents fd ~offset:0L ~length:4096L ~max:0);
  refuses "max above the buffer ceiling" (fun () ->
      Eio_fs_unix.extents fd ~offset:0L ~length:4096L ~max:65537);
  refuses "a negative offset" (fun () ->
      Eio_fs_unix.extents fd ~offset:(-1L) ~length:4096L ~max:16);
  refuses "a negative length" (fun () ->
      Eio_fs_unix.extents fd ~offset:0L ~length:(-1L) ~max:16)

(* The whole reason these three live in this library rather than beside a
   caller: they run on a system thread with the runtime system released, so a
   walk of a fragmented file suspends only the fiber walking it. Without the
   system thread the loop below has no suspension point in it at all and the
   ticking fiber cannot run until the walk has finished, which is what this
   case refutes.

   WHAT IT DOES NOT REFUTE: releasing the runtime system around the syscalls.
   That half is load-bearing, but this case makes short calls and the fiber
   gets its turn between them either way, so it cannot see a stub that holds
   the domain for each whole call. [test_lock_wait_does_not_block_eio] binds
   that half, holding its call open while another process holds the lock. *)
let test_sparse_map_does_not_block_eio () =
  with_sparse_file @@ fun _env fd ~size ->
  let ran = ref false in
  Eio.Switch.run @@ fun sw ->
  (* The fork runs the ticking fiber at once, and its yield puts it behind
     this one: it runs again only when the walk suspends. *)
  Eio.Fiber.fork ~sw (fun () ->
      Eio.Fiber.yield ();
      ran := true);
  for _ = 1 to 2000 do
    ignore (Eio_fs_unix.seek_data fd 0L : int64 option);
    ignore
      (Eio_fs_unix.extents fd ~offset:0L ~length:size ~max:8
        : Eio_fs_unix.extent list)
  done;
  Alcotest.(check bool)
    "another fiber ran while the map was being walked" true !ran

(* The in-memory backend registers its barrier as a no-op -- volatile storage
   has nothing to sync -- so the platter-strength entry point runs unchanged
   over it too. *)
let test_sync_dir_in_memory_no_op () =
  Eio_mock.Backend.run @@ fun () ->
  Eio_fs.run @@ fun env -> Eio_fs_unix.sync_dir env#fs

(* An unlocked lease holds nothing through any descriptor that shares its
   open file description: a process that inherited it lives on, and the lease
   is free for the next taker all the same. *)
let test_lease_unlock_frees_inherited_descriptor () =
  with_real_dir_env @@ fun _env dir ->
  let lock = dir / "lease" in
  let wait_child pid =
    let rec loop () =
      match Unix.waitpid [] pid with
      | answer -> answer
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
    in
    loop ()
  in
  let child =
    Eio_fs_unix.Lease.with_exclusive lock @@ fun lease ->
    let fd =
      Eio_unix.Fd.use_exn "test unlocked lease"
        (Eio_fs_unix.Lease.fd lease)
        Fun.id
    in
    Unix.clear_close_on_exec fd;
    let announced, announce = Unix.pipe ~cloexec:true () in
    Fun.protect ~finally:(fun () -> Unix.close announced) @@ fun () ->
    let pid =
      Fun.protect
        ~finally:(fun () ->
          Unix.close announce;
          Unix.set_close_on_exec fd)
        (fun () ->
          Unix.create_process Sys.executable_name
            [| Sys.executable_name; "--hold-eio-fs-lease" |]
            Unix.stdin announce Unix.stderr)
    in
    Eio_unix.await_readable announced;
    let said = Bytes.create 1 in
    if Unix.read announced said 0 1 <> 1 || Bytes.get said 0 <> 'R' then begin
      (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ());
      ignore (wait_child pid);
      Alcotest.fail "lease child ended before it said it runs"
    end;
    (try Eio_fs_unix.Lease.unlock lease
     with e ->
       (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ());
       ignore (wait_child pid);
       raise e);
    pid
  in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.kill child Sys.sigterm with Unix.Unix_error _ -> ());
      ignore (wait_child child))
    (fun () ->
      (match Eio_fs_unix.Lease.with_exclusive ~block:`No lock (fun _ -> ()) with
      | () -> ()
      | exception Eio_fs_unix.Lock_unavailable _ ->
          Alcotest.fail "an unlocked lease was still held by its inheritor");
      match Unix.waitpid [ Unix.WNOHANG ] child with
      | 0, _ -> ()
      | _ -> Alcotest.fail "lease child ended before the lease was taken")

(* The holder lets go only when a sibling fiber tells it to, and the sibling
   runs only once the wait has begun: a wait that held the domain would never
   be answered, and the holder would let go at its own bound, exiting 3. *)
let test_path_usage_counts_allocated_tree_without_following_links () =
  with_real_dir @@ fun dir ->
  Eio.Path.mkdir ~perm:0o755 (dir / "sub");
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "a") "a";
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "sub/b") "payload";
  Eio.Path.symlink ~link_to:"sub" (dir / "link");
  let paths = [ dir; dir / "a"; dir / "sub"; dir / "sub/b"; dir / "link" ] in
  let expected_bytes, expected_mtime =
    List.fold_left
      (fun (bytes, mtime) path ->
        let stat = Eio.Path.stat ~follow:false path in
        ( Int64.add bytes (Int64.mul stat.blocks 512L),
          Float.max mtime stat.mtime ))
      (0L, 0.) paths
  in
  let usage = Eio_fs.Path.usage dir in
  Alcotest.(check int64)
    "allocated blocks, with the symlink counted once" expected_bytes
    usage.allocated_bytes;
  Alcotest.(check (float 0.))
    "latest tree mtime" expected_mtime usage.latest_mtime

(* What a copy of a tree will move, asked of the tree before the copy starts.

   The figures are the fixture's own, not a second reading of the same stats:
   two regular files of one and seven bytes, under a directory, beside a
   symbolic link whose target is three characters. A walk that counted the link
   would report three files and eleven bytes, and one that counted the directory
   would report whatever the filesystem gives a directory entry -- so the tree
   separates content from the things that carry it. *)
let test_path_usage_counts_the_files_a_copy_would_move () =
  with_real_dir @@ fun dir ->
  Eio.Path.mkdir ~perm:0o755 (dir / "sub");
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "a") "a";
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "sub/b") "payload";
  Eio.Path.symlink ~link_to:"sub" (dir / "link");
  let usage = Eio_fs.Path.usage dir in
  Alcotest.(check int) "regular files, and nothing else" 2 usage.files;
  Alcotest.(check int64)
    "the length of those files, summed" 8L usage.apparent_bytes;
  Alcotest.(check bool)
    "which is no more than the tree allocates" true
    (Int64.compare usage.apparent_bytes usage.allocated_bytes <= 0)

(* The walk usage reads, given to a caller: each entry once, with its own
   stat, a symbolic link as itself and never what it names. *)
let test_path_iter_visits_each_entry_once () =
  with_real_dir @@ fun dir ->
  Eio.Path.mkdir ~perm:0o755 (dir / "sub");
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "a") "a";
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "sub/b") "payload";
  Eio.Path.symlink ~link_to:"sub" (dir / "link");
  let seen = ref [] in
  Eio_fs.Path.iter ~max_fibers:2
    (fun path (stat : Eio.File.Stat.t) ->
      let name = if path == dir then "." else Filename.basename (snd path) in
      let kind =
        match stat.kind with
        | `Directory -> "dir"
        | `Regular_file -> "file"
        | `Symbolic_link -> "link"
        | _ -> "other"
      in
      seen := (name, kind) :: !seen)
    dir;
  Alcotest.(check (list (pair string string)))
    "every entry, once"
    [
      (".", "dir");
      ("a", "file");
      ("b", "file");
      ("link", "link");
      ("sub", "dir");
    ]
    (List.sort compare !seen)

(* An empty tree has nothing to move, and says so rather than reporting the
   directory that holds nothing as content. *)
let test_path_usage_of_an_empty_tree_moves_nothing () =
  with_real_dir @@ fun dir ->
  let usage = Eio_fs.Path.usage dir in
  Alcotest.(check int) "no files" 0 usage.files;
  Alcotest.(check int64) "no bytes to carry" 0L usage.apparent_bytes

(* A path reached straight through the unconfined filesystem is named by the
   spelling the host knows it under, so a message carrying that name hands its
   reader something to open, stat or remove rather than a label private to the
   program that printed it. *)
let test_name_is_the_host_spelling () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "image.raw") "payload";
  let name = Eio_fs.Path.name (dir / "image.raw") in
  Alcotest.(check string)
    "a path on the host filesystem is named by its native spelling"
    (Eio.Path.native_exn (dir / "image.raw"))
    name;
  Alcotest.(check bool)
    "the name picks the file out for anything outside the program" true
    (Sys.file_exists name)

(* A file reached through an opened directory has a second rendering, and it is
   the wrong one to name it by: a directory capability is labelled with the
   basename it was opened under, so Eio prints a member of it as
   "<label:member>", which points at no file on the host and matches no path the
   caller asked for. The name stays the full native path, so one file answers to
   one name whichever capability reached it. *)
let test_name_of_a_member_of_an_opened_subtree () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Or_truncate 0o644) (dir / "shadow") "root:x:0:0:::\n";
  Eio.Switch.run @@ fun sw ->
  let member = Eio.Path.open_subtree ~sw dir / "shadow" in
  let name = Eio_fs.Path.name member in
  Alcotest.(check string)
    "a member of an opened subtree is named by its full native path"
    (Eio.Path.native_exn (dir / "shadow"))
    name;
  Alcotest.(check bool)
    "the name picks the file out for anything outside the program" true
    (Sys.file_exists name);
  Alcotest.(check string)
    "one file answers to one name, whichever capability reached it"
    (Eio_fs.Path.name (dir / "shadow"))
    name

(* Linux renameat2(RENAME_NOREPLACE) and Darwin renameatx_np(RENAME_EXCL)
   require refusal when the destination already exists. The source survives. *)
let test_exclusive_rename_refuses_existing_names () =
  with_real_dir @@ fun dir ->
  let source = dir / "source" and target = dir / "target" in
  Eio.Path.save ~create:(`Exclusive 0o600) source "new";
  Eio.Path.save ~create:(`Exclusive 0o600) target "old";
  let rename () =
    Eio_fs_sync.Rename.exclusive Eio_fs_unix.exclusive_rename source target
  in
  (match rename () with
  | () -> Alcotest.fail "exclusive rename replaced a file"
  | exception Eio.Io (Eio.Fs.E (Already_exists _), _) -> ());
  Alcotest.(check string) "target retained" "old" (Eio.Path.load target);
  Eio.Path.unlink target;
  Eio.Path.symlink ~link_to:"missing" target;
  (match rename () with
  | () -> Alcotest.fail "exclusive rename replaced a dangling link"
  | exception Eio.Io (Eio.Fs.E (Already_exists _), _) -> ());
  Alcotest.(check string) "link retained" "missing" (Eio.Path.read_link target);
  Alcotest.(check string) "source retained" "new" (Eio.Path.load source)

let test_exclusive_rename_refuses_embedded_nul () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "source") "payload";
  List.iter
    (fun (source, target) ->
      (match
         Eio_fs_sync.Rename.exclusive Eio_fs_unix.exclusive_rename
           (dir / source) (dir / target)
       with
      | () -> Alcotest.fail "an embedded NUL reached the filesystem"
      | exception Eio.Io _ -> ());
      Alcotest.(check string)
        "source unchanged" "payload"
        (Eio.Path.load (dir / "source"));
      Alcotest.(check bool)
        "truncated target absent" true
        (Eio.Path.kind ~follow:false (dir / "target") = `Not_found))
    [ ("source\000suffix", "target"); ("source", "target\000suffix") ]

let test_exclusive_publication_reaches_crash_model () =
  with_real_dir @@ fun dir ->
  let ctl = Crash.v () in
  let fs = Crash.wrap ctl dir in
  let config = Eio_fs_sync.{ durable = true; perm = 0o600; max_bytes = 7L } in
  Eio_fs_sync.publish ~config ~mode:`Exclusive
    ~rename:Eio_fs_unix.exclusive_rename (fs / "state")
    (Eio.Flow.copy_string "payload");
  Crash.crash ctl;
  Alcotest.(check string)
    "published bytes survive" "payload"
    (Eio.Path.load (Crash.post_crash ctl / "state"))

let test_concurrent_exclusive_publications_have_one_winner () =
  with_real_dir @@ fun dir ->
  let config = Eio_fs_sync.{ durable = true; perm = 0o600; max_bytes = 3L } in
  let save text () =
    match
      Eio_fs_sync.publish ~config ~mode:`Exclusive
        ~rename:Eio_fs_unix.exclusive_rename (dir / "winner")
        (Eio.Flow.copy_string text)
    with
    | () -> Some text
    | exception Eio.Io (Eio.Fs.E (Already_exists _), _) -> None
  in
  let first, second = Eio.Fiber.pair (save "one") (save "two") in
  match (first, second) with
  | Some expected, None | None, Some expected ->
      Alcotest.(check string)
        "the winner owns the target" expected
        (Eio.Path.load (dir / "winner"))
  | _ -> Alcotest.fail "exactly one exclusive publication must succeed"

let test_exclusive_rename_keeps_open_parent () =
  with_real_dir @@ fun dir ->
  Eio.Path.mkdir ~perm:0o700 (dir / "parent");
  Eio.Path.mkdir ~perm:0o700 (dir / "elsewhere");
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "parent" / "source") "payload";
  Eio.Switch.run @@ fun sw ->
  let parent = Eio.Path.open_dir ~sw (dir / "parent") in
  Eio.Path.rename (dir / "parent") (dir / "moved");
  Eio.Path.symlink ~link_to:"elsewhere" (dir / "parent");
  Eio_fs_sync.Rename.exclusive Eio_fs_unix.exclusive_rename (parent / "source")
    (parent / "target");
  Alcotest.(check string)
    "original directory holds the move" "payload"
    (Eio.Path.load (dir / "moved" / "target"));
  Alcotest.(check (list string))
    "replacement directory untouched" []
    (Eio.Path.read_dir (dir / "elsewhere"))

(* xattr(7): a value is a byte string, and the no-follow calls act on a link
   itself. The value holds a NUL byte, which a C-string round trip would cut. *)
let user_value = "v\000alue"

let supported f =
  try f ()
  with Unix.Unix_error ((Unix.EOPNOTSUPP | Unix.ENOSYS), _, _) ->
    Alcotest.skip ()

let test_xattr_round_trip () =
  with_real_dir @@ fun dir ->
  let file = dir / "f" in
  Eio.Path.save ~create:(`Exclusive 0o644) file "data";
  supported @@ fun () ->
  Eio_fs_unix.set_xattr file "user.b" "second";
  Eio_fs_unix.set_xattr file "user.a" user_value;
  let got =
    List.filter
      (fun (n, _) -> String.starts_with ~prefix:"user." n)
      (Eio_fs_unix.xattrs file)
  in
  Alcotest.(check (list (pair string string)))
    "user.* attributes, in name order"
    [ ("user.a", user_value); ("user.b", "second") ]
    got

let test_xattr_does_not_follow () =
  with_real_dir @@ fun dir ->
  let file = dir / "target" and link = dir / "link" in
  Eio.Path.save ~create:(`Exclusive 0o644) file "data";
  Eio.Path.symlink ~link_to:"target" link;
  supported @@ fun () ->
  Eio_fs_unix.set_xattr file "user.a" user_value;
  Alcotest.(check (option string))
    "the link does not report its target's attribute" None
    (List.assoc_opt "user.a" (Eio_fs_unix.xattrs link))

(* A revoked tree keeps no write bit, its links untouched, and its owner can
   be granted it again. *)
let test_revoke_writes () =
  with_real_dir @@ fun dir ->
  let tree = dir / "tree" in
  Eio.Path.mkdirs ~perm:0o755 (tree / "sub");
  Eio.Path.save ~create:(`Exclusive 0o644) (tree / "sub" / "file") "data";
  Eio.Path.save ~create:(`Exclusive 0o444) (tree / "kept") "data";
  Eio.Path.symlink ~link_to:"sub/file" (tree / "link");
  Eio_fs_unix.revoke_writes tree;
  let perm p = (Eio.Path.stat ~follow:false p).perm in
  Alcotest.(check (list int))
    "no entry keeps a write bit"
    [ 0o555; 0o555; 0o444; 0o444 ]
    (List.map perm [ tree; tree / "sub"; tree / "sub" / "file"; tree / "kept" ]);
  Alcotest.(check string)
    "the link is left" "sub/file"
    (Eio.Path.read_link (tree / "link"));
  Eio_fs_unix.grant_owner tree

(* The lease is a kernel flock, which dies with its holder: a process that
   exits holding it leaves no stale lock, and the next taker is granted it at
   once, with no takeover. *)
let test_lease_dies_with_its_holder () =
  with_real_dir_env @@ fun env dir ->
  let lock = dir / "lease" in
  let manager = Eio.Stdenv.process_mgr env in
  let self = Sys.executable_name in
  Alcotest.check status "the holder exited holding the lease" (`Exited 0)
    ( Eio.Switch.run @@ fun sw ->
      Eio.Process.await
        (Eio.Process.spawn ~sw manager ~executable:self
           [ self; "--exit-holding-eio-fs-lease"; Eio.Path.native_exn lock ]) );
  Eio_fs_unix.Lease.with_exclusive ~block:`No lock (fun _ -> ())

(* A lease a fiber of this process holds is refused to another fiber as held by
   this process, which a reader must not take for another process: the
   refusal says so, and names no pid that reads as a foreign holder. *)
let test_lease_refusal_names_a_fiber () =
  with_real_dir_env @@ fun _env dir ->
  let lock = dir / "lease" in
  Eio_fs_unix.Lease.with_exclusive ~contents:"preparing lib\n" lock @@ fun _ ->
  match Eio_fs_unix.Lease.with_exclusive ~block:`No lock (fun _ -> ()) with
  | () -> Alcotest.fail "a lease a fiber holds was granted"
  | exception Eio_fs_unix.Lock_unavailable refusal ->
      let said = Fmt.str "%a" Eio_fs_unix.pp_refusal refusal in
      let has sub =
        let n = String.length sub and m = String.length said in
        let rec at i =
          i + n <= m && (String.sub said i n = sub || at (i + 1))
        in
        at 0
      in
      Alcotest.(check bool)
        ("another fiber of this process: " ^ said)
        true
        (has "held by another fiber of this process");
      Alcotest.(check bool)
        ("what the holder is doing: " ^ said)
        true (has "preparing lib");
      Alcotest.(check bool)
        ("no pid as a foreign holder: " ^ said)
        false
        (Fmt.kstr has "process %d" (Unix.getpid ()))

let test_switch_lease_release () =
  with_real_dir @@ fun dir ->
  let lock = dir / "lease" in
  Eio.Switch.run @@ fun sw ->
  let lease = Eio_fs_unix.Lease.take ~sw lock in
  (match Eio_fs_unix.Lease.with_exclusive ~block:`No lock (fun _ -> ()) with
  | () -> Alcotest.fail "a contender acquired the switch's lease"
  | exception Eio_fs_unix.Lock_unavailable _ -> ());
  Eio_fs_unix.Lease.release lease;
  Eio_fs_unix.Lease.release lease;
  Eio_fs_unix.Lease.with_exclusive ~block:`No lock (fun _ -> ())

let test_switch_lease_exception () =
  with_real_dir @@ fun dir ->
  let lock = dir / "lease" in
  let exception End in
  (match
     Eio.Switch.run (fun sw ->
         ignore (Eio_fs_unix.Lease.take ~sw lock);
         raise End)
   with
  | () -> Alcotest.fail "the holder exception disappeared"
  | exception End -> ());
  Eio_fs_unix.Lease.with_exclusive ~block:`No lock (fun _ -> ())

let test_lease_waits_out_readers () =
  with_real_dir_env @@ fun _env dir ->
  let lock = dir / "readers" and gate = dir / "readers.gate" in
  let looking, looked = Eio.Promise.create () in
  let waiting, waited = Eio.Promise.create () in
  let entered = ref false in
  Eio.Fiber.both
    (fun () ->
      Eio_fs_unix.Lease.with_shared lock (fun _ ->
          Eio.Promise.resolve looked ();
          Eio.Promise.await waiting))
    (fun () ->
      Eio.Promise.await looking;
      Eio_fs_unix.Lease.with_exclusive ~gate ~block:`Readers
        ~on_wait:(fun () -> Eio.Promise.resolve waited ())
        lock
        (fun _ -> entered := true));
  Alcotest.(check bool) "taken once the look let go" true !entered;
  Alcotest.(check bool)
    "it said it waits" true
    (Option.is_some (Eio.Promise.peek waiting));
  Eio_fs_unix.Lease.with_exclusive lock (fun _ ->
      match
        Eio_fs_unix.Lease.with_exclusive ~gate ~block:`Readers lock (fun _ ->
            ())
      with
      | () -> Alcotest.fail "an exclusive holder did not refuse the take"
      | exception Eio_fs_unix.Lock_unavailable _ -> ());
  match Eio_fs_unix.Lease.with_exclusive ~block:`Readers lock (fun _ -> ()) with
  | () -> Alcotest.fail "a take for readers with no gate was made"
  | exception Invalid_argument _ -> ()

(* A take that waits for readers waits for nothing else, whichever instant
   another take comes in: a reader holds the lease shared, so a take with
   [`Readers] is refused at once, finds only the reader, and says it waits
   (on_wait); there the reader lets go and another process takes the lease
   exclusively through the same gate, before this take asks the kernel
   again, the interleaving forced by reading that process's answer with the
   domain blocked, so no fiber runs in between. That process is refused, and
   this take is granted as the reader let go, while it still runs. A take
   that read the holders once, before its blocking take, let that process in
   and waited behind it for its whole hold. *)
let test_lease_waits_for_readers_alone () =
  with_real_dir_env @@ fun _env dir ->
  let lock = dir / "readers" and gate = dir / "readers.gate" in
  Eio.Path.save ~create:(`Or_truncate 0o600) lock "";
  let to_child, child_in = Unix.pipe ~cloexec:true () in
  let child_out, from_child = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process Sys.executable_name
      [|
        Sys.executable_name;
        "--take-gated-eio-fs-lease";
        Eio.Path.native_exn gate;
        Eio.Path.native_exn lock;
      |]
      to_child from_child Unix.stderr
  in
  Unix.close to_child;
  Unix.close from_child;
  let ended = ref false in
  let ends () =
    if not !ended then begin
      ended := true;
      Unix.close child_in;
      let rec reap () =
        match Unix.waitpid [] pid with
        | _ -> ()
        | exception Unix.Unix_error (Unix.EINTR, _, _) -> reap ()
      in
      reap ()
    end
  in
  Fun.protect ~finally:(fun () ->
      ends ();
      Unix.close child_out)
  @@ fun () ->
  let take () =
    ignore (Unix.write_substring child_in "take\n" 0 5 : int);
    let b = Bytes.create 16 in
    let n = Unix.read child_out b 0 16 in
    String.trim (Bytes.sub_string b 0 n)
  in
  Eio.Switch.run @@ fun sw ->
  let reader, set_reader = Eio.Promise.create () in
  let read, set_read = Eio.Promise.create () in
  Eio.Fiber.fork ~sw (fun () ->
      Eio_fs_unix.Lease.with_shared ~block:`No ~create:`Never lock (fun lease ->
          Eio.Promise.resolve set_reader lease;
          Eio.Promise.await read));
  let reader = Eio.Promise.await reader in
  let answer, set_answer = Eio.Promise.create () in
  let on_wait () =
    if not (Eio.Promise.is_resolved answer) then begin
      Eio_fs_unix.Lease.unlock reader;
      Eio.Promise.resolve set_answer (take ())
    end
  in
  let took =
    Eio.Fiber.fork_promise ~sw (fun () ->
        Eio_fs_unix.Lease.with_exclusive ~gate ~block:`Readers ~on_wait lock
          ignore)
  in
  let answer = Eio.Promise.await answer in
  Eio.Promise.resolve set_read ();
  Alcotest.(check string) "the other process is refused" "refused" answer;
  match Eio.Promise.await took with
  | Ok () -> ends ()
  | Error e -> Alcotest.failf "the take was not granted: %a" Fmt.exn e

(* A remover of a lease removes its gate holding it, and a take that waited
   on that gate takes the file its name holds next, which the name then
   shows held: a take that kept the removed file excludes no other. *)
let test_lease_gate_removed_under_a_waiter () =
  with_real_dir_env @@ fun _env dir ->
  let lock = dir / "removed" and gate = dir / "removed.gate" in
  let at_gate = ref `Not_taken in
  ( Eio.Switch.run @@ fun sw ->
    Eio_fs_unix.Lease.with_exclusive ~gate lock @@ fun _ ->
    Eio.Fiber.fork ~sw (fun () ->
        Eio_fs_unix.Lease.with_exclusive ~gate ~block:`Yes lock (fun _ ->
            at_gate :=
              if not (Eio.Path.is_file gate) then `Gone
              else
                match
                  Eio_fs_unix.Lease.with_exclusive ~block:`No gate ignore
                with
                | () -> `Free
                | exception Eio_fs_unix.Lock_unavailable _ -> `Held));
    Eio.Path.unlink gate;
    Eio.Path.unlink lock );
  match !at_gate with
  | `Held -> ()
  | `Free -> Alcotest.fail "the waiter holds no lock on the gate at its name"
  | `Gone -> Alcotest.fail "the waiter holds a gate no name holds"
  | `Not_taken -> Alcotest.fail "the waiter never took the lease"

(* Presence: a process is present in a file while a hold of its stands, holds
   nesting, and absent once the last ends; another process is present while it
   holds its byte and absent once it lets go. The lock is the kernel's, so
   another process meets this one's hold: a hold that only counts is caught
   there, a count that lets go at the first hold's end at the nested hold, and
   a look that answers for any lock of the file rather than the process's own
   byte at the byte of no process. *)
let test_presence () =
  with_real_dir_env @@ fun env dir ->
  let clock = Eio.Stdenv.clock env in
  let file = dir / "present" in
  let self = Unix.getpid () in
  let present pid = Eio_fs_unix.Presence.held file pid in
  let manager = Eio.Stdenv.process_mgr env in
  let exe = Sys.executable_name in
  let try_lock () =
    Eio.Switch.run @@ fun sw ->
    Eio.Process.await
      (Eio.Process.spawn ~sw manager ~executable:exe
         [ exe; "--try-eio-fs-lock"; Eio.Path.native_exn file ])
  in
  Alcotest.(check bool) "absent before any hold" false (present self);
  Eio.Switch.run (fun outer ->
      Eio_fs_unix.Presence.hold ~sw:outer file;
      Eio.Switch.run (fun inner ->
          Eio_fs_unix.Presence.hold ~sw:inner file;
          Alcotest.(check bool) "present in a nested hold" true (present self));
      Alcotest.(check bool)
        "present while the outer hold stands" true (present self);
      Alcotest.check status "another process meets the hold" (`Exited 3)
        (try_lock ()));
  Alcotest.(check bool) "absent once the last hold ended" false (present self);
  Alcotest.check status "and the kernel's lock is let go" (`Exited 0)
    (try_lock ());
  Eio.Switch.run @@ fun sw ->
  let child, release =
    holding_process ~sw ~env ~clock ~kind:"presence" ~lock:file
  in
  let pid = Eio.Process.pid child in
  let nobody = if pid + 1 = self then pid + 2 else pid + 1 in
  Alcotest.(check bool) "another process is present" true (present pid);
  Alcotest.(check bool) "a process of no hold is absent" false (present nobody);
  Alcotest.check status "the other process lets go" (`Exited 0) (release ());
  Alcotest.(check bool) "and is absent once it ended" false (present pid)

let lease_unlock_test_case =
  Alcotest.test_case "an unlocked lease frees its inheritor" `Quick
    test_lease_unlock_frees_inherited_descriptor

let lease_readers_test_case =
  Alcotest.test_case "a lease taker waits out a reader's look" `Quick
    test_lease_waits_out_readers

let lease_readers_alone_test_case =
  Alcotest.test_case "a lease taker waits for readers alone" `Quick
    test_lease_waits_for_readers_alone

let lease_gate_removed_test_case =
  Alcotest.test_case "a removed gate is taken again by its waiter" `Quick
    test_lease_gate_removed_under_a_waiter

let lease_suite =
  ( "lease",
    [
      lease_unlock_test_case;
      lease_readers_test_case;
      lease_readers_alone_test_case;
      lease_gate_removed_test_case;
    ] )

let suite =
  ( "eio_fs_unix",
    [
      Alcotest.test_case "a switch lease releases once" `Quick
        test_switch_lease_release;
      Alcotest.test_case "a switch lease ends on exception" `Quick
        test_switch_lease_exception;
      Alcotest.test_case "exclusive rename refuses existing names" `Quick
        test_exclusive_rename_refuses_existing_names;
      Alcotest.test_case "a lease dies with its holder" `Quick
        test_lease_dies_with_its_holder;
      Alcotest.test_case "a lease refusal names a fiber" `Quick
        test_lease_refusal_names_a_fiber;
      Alcotest.test_case "exclusive rename refuses embedded NUL" `Quick
        test_exclusive_rename_refuses_embedded_nul;
      Alcotest.test_case "exclusive publication reaches crash model" `Quick
        test_exclusive_publication_reaches_crash_model;
      Alcotest.test_case "concurrent exclusive publications have one winner"
        `Quick test_concurrent_exclusive_publications_have_one_winner;
      Alcotest.test_case "exclusive rename keeps its open parent" `Quick
        test_exclusive_rename_keeps_open_parent;
      Alcotest.test_case "name is the host's spelling of the path" `Quick
        test_name_is_the_host_spelling;
      Alcotest.test_case "name of a member of an opened subtree" `Quick
        test_name_of_a_member_of_an_opened_subtree;
      Alcotest.test_case "barrier after rename" `Quick
        test_sync_dir_after_rename;
      Alcotest.test_case "barrier empty and repeated" `Quick
        test_sync_dir_empty_and_repeated;
      Alcotest.test_case "barrier lets a sibling fiber run" `Quick
        test_sync_dir_lets_a_sibling_fiber_run;
      Alcotest.test_case "barrier reaches the directory held" `Quick
        test_sync_dir_barriers_the_held_directory;
      Alcotest.test_case "barrier refuses a name a link took" `Quick
        test_sync_dir_refuses_a_name_a_link_took;
      Alcotest.test_case "file barrier asks the registration first" `Quick
        test_sync_file_asks_the_registration_before_the_descriptor;
      Alcotest.test_case "file barrier takes an unregistered file's descriptor"
        `Quick test_sync_file_takes_the_descriptor_when_nothing_is_registered;
      Alcotest.test_case "file barrier survives a modelled cut" `Quick
        test_sync_file_under_the_crash_model_survives_the_cut;
      Alcotest.test_case "file barrier on a plain POSIX file" `Quick
        test_sync_file_on_a_plain_posix_file;
      Alcotest.test_case "full_fsync on a file" `Quick test_full_fsync_file;
      Alcotest.test_case "full_fsync surfaces errors" `Quick
        test_full_fsync_surfaces_errors;
      Alcotest.test_case "statvfs reports raw block capacity" `Quick
        test_statvfs_reports_raw_block_capacity;
      Alcotest.test_case "clone_tree" `Quick test_clone_tree;
      Alcotest.test_case "clone_trees" `Quick test_clone_trees;
      Alcotest.test_case "remove_tree" `Quick test_remove_tree;
      Alcotest.test_case "remove_tree stops above a refusal" `Quick
        test_remove_tree_refused;
      Alcotest.test_case "remove_tree_exn raises each refusal" `Quick
        test_remove_tree_exn;
      Alcotest.test_case "remove_tree's hops follow its directories" `Quick
        test_remove_tree_hops;
      Alcotest.test_case "remove_tree ends at a cancellation" `Quick
        test_remove_tree_cancelled;
      Alcotest.test_case "pread leaves the descriptor's offset" `Quick
        (pread_leaves_the_offset "pread" Eio_fs_unix.pread);
      Alcotest.test_case "pread_cached leaves the descriptor's offset" `Quick
        (pread_leaves_the_offset "pread_cached" Eio_fs_unix.pread_cached);
      Alcotest.test_case "pread_cached hands a long read to pread" `Quick
        test_pread_cached_bound;
      Alcotest.test_case "pwrite leaves the descriptor's offset" `Quick
        test_pwrite_leaves_the_offset;
      Alcotest.test_case "seek_data and seek_hole walk a sparse file" `Quick
        test_seek_data_and_hole_walk_the_file;
      Alcotest.test_case "extents report the physical map" `Quick
        test_extents_report_the_physical_map;
      Alcotest.test_case "extents step past a hole" `Quick
        test_extents_step_past_a_hole;
      Alcotest.test_case "extents honour max" `Quick test_extents_honour_max;
      Alcotest.test_case "extents refuse a batch they cannot hold" `Quick
        test_extents_refuse_a_batch_they_cannot_hold;
      Alcotest.test_case "the sparse map does not block Eio" `Quick
        test_sparse_map_does_not_block_eio;
      Alcotest.test_case "in-memory barrier is a no-op" `Quick
        test_sync_dir_in_memory_no_op;
      lease_unlock_test_case;
      lease_readers_test_case;
      lease_readers_alone_test_case;
      lease_gate_removed_test_case;
      Alcotest.test_case "path usage is allocated and symlink-safe" `Quick
        test_path_usage_counts_allocated_tree_without_following_links;
      Alcotest.test_case "path usage counts what a copy would move" `Quick
        test_path_usage_counts_the_files_a_copy_would_move;
      Alcotest.test_case "path iter visits each entry once" `Quick
        test_path_iter_visits_each_entry_once;
      Alcotest.test_case "path usage of an empty tree moves nothing" `Quick
        test_path_usage_of_an_empty_tree_moves_nothing;
      Alcotest.test_case "xattr(7) values round-trip byte for byte" `Quick
        test_xattr_round_trip;
      Alcotest.test_case "xattr(7) calls do not follow a final link" `Quick
        test_xattr_does_not_follow;
      Alcotest.test_case "a revoked tree keeps no write bit" `Quick
        test_revoke_writes;
      Alcotest.test_case "empty a directory without removing its root" `Quick
        test_empty_tree;
      Alcotest.test_case "a presence stands while a hold of its process does"
        `Quick test_presence;
    ] )
