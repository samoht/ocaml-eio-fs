(* A batch is confined to its directory as openat(2) with O_NOFOLLOW resolves
   it one component at a time: no [..], no symbolic link before the last
   component, and every operation answers for itself. *)
module Batch = Eio_fs_unix.Batch

let outside_contents = "outside, must not change"

(* [with_tree fn] makes [base/inside], the batch root, beside [base/outside], a
   file, and [base/outside_dir], an empty directory, and calls [fn] with the
   native base and the open batch. *)
let with_tree fn =
  Eio_main.run @@ fun env ->
  let fs = Eio.Stdenv.fs env in
  let base = Filename.temp_dir "eio-fs-batch" "" in
  Fun.protect
    ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true Eio.Path.(fs / base))
    (fun () ->
      Unix.mkdir (Filename.concat base "inside") 0o755;
      Unix.mkdir (Filename.concat base "outside_dir") 0o755;
      Out_channel.with_open_bin (Filename.concat base "outside") (fun oc ->
          output_string oc outside_contents);
      Eio.Switch.run @@ fun sw ->
      let batch = Batch.v ~sw Eio.Path.(fs / Filename.concat base "inside") in
      fn base batch)

let read path = In_channel.with_open_bin path In_channel.input_all

(* The identity of what must not change: the outside file's bytes catch a
   write through an escape, and the outside directory's listing catches a
   creation, a rename or a symbolic link made there. *)
let check_outside base =
  Alcotest.(check string)
    "outside file untouched" outside_contents
    (read (Filename.concat base "outside"));
  Alcotest.(check (array string))
    "outside directory untouched" [||]
    (Sys.readdir (Filename.concat base "outside_dir"));
  Alcotest.(check (list string))
    "nothing new beside the root"
    [ "inside"; "outside"; "outside_dir" ]
    (List.sort compare (Array.to_list (Sys.readdir base)))

let refused message = function
  | Error (`Refused _) -> ()
  | Error (#Batch.error as e) ->
      Alcotest.failf "%s: expected a refusal, got %a" message Batch.pp_error e
  | Ok _ -> Alcotest.failf "%s: expected a refusal, got success" message

let escaping path = Batch.Create { path; perm = 0o644; contents = "escaped" }

let test_dotdot () =
  with_tree @@ fun base batch ->
  let ops =
    [
      escaping "../outside";
      escaping "../escaped";
      escaping "sub/../../escaped";
      Batch.Mkdir { path = "../outside_dir/x"; perm = 0o755 };
      Batch.Symlink { path = "../outside_dir/l"; target = "x" };
      Batch.Rename { src = "../outside"; dst = "stolen" };
      Batch.Link { src = "../outside"; dst = "stolen" };
      Batch.Link { src = "f"; dst = "../outside_dir/aliased" };
      Batch.Unlink { path = "../outside"; dir = false };
      escaping "/tmp/escaped";
      escaping "./a";
      escaping "a//b";
      escaping "";
    ]
  in
  let results = Batch.run batch ops in
  Alcotest.(check int)
    "one result per op" (List.length ops) (List.length results);
  List.iteri (fun i r -> refused (Fmt.str "op %d" i) r) results;
  check_outside base;
  Alcotest.(check (array string))
    "root still empty" [||]
    (Sys.readdir (Filename.concat base "inside"))

let test_symlink_component () =
  with_tree @@ fun base batch ->
  let inside = Filename.concat base "inside" in
  Unix.symlink "../outside_dir" (Filename.concat inside "link");
  Unix.symlink "../outside" (Filename.concat inside "leaf");
  Out_channel.with_open_bin (Filename.concat inside "f") (fun oc ->
      output_string oc "f");
  let results =
    Batch.run batch
      [
        escaping "link/x";
        Batch.Mkdir { path = "link/sub"; perm = 0o755 };
        Batch.Symlink { path = "link/s"; target = "x" };
        Batch.Rename { src = "f"; dst = "link/f" };
        Batch.Link { src = "f"; dst = "link/aliased" };
        Batch.Lstat "link/x";
      ]
  in
  List.iteri (fun i r -> refused (Fmt.str "op %d" i) r) results;
  (* The last component is never followed: creating over a planted link to
     the outside file fails with EEXIST and writes nothing through it. *)
  (match Batch.run batch [ escaping "leaf" ] with
  | [ Error (`Unix (Unix.EEXIST, _, _)) ] -> ()
  | [ Error e ] ->
      Alcotest.failf "leaf: expected EEXIST, got %a" Batch.pp_error e
  | _ -> Alcotest.fail "leaf: expected EEXIST");
  check_outside base

(* [linkat(2)] with no flags links the symbolic link at [src] itself (IEEE Std
   1003.1-2017, linkat), so a planted link to the outside file gains a second
   name while the outside file keeps its one. A regular file beneath the root
   gains a second name sharing its inode. *)
let test_link () =
  with_tree @@ fun base batch ->
  let inside = Filename.concat base "inside" in
  Unix.symlink "../outside" (Filename.concat inside "leaf");
  Out_channel.with_open_bin (Filename.concat inside "f") (fun oc ->
      output_string oc "f");
  (match
     Batch.run batch
       [
         Batch.Link { src = "f"; dst = "g" };
         Batch.Link { src = "leaf"; dst = "leaf2" };
       ]
   with
  | [ Ok Batch.Done; Ok Batch.Done ] -> ()
  | _ -> Alcotest.fail "expected both links to be made");
  let f = Unix.lstat (Filename.concat inside "f")
  and g = Unix.lstat (Filename.concat inside "g") in
  Alcotest.(check int) "g shares f's inode" f.Unix.st_ino g.Unix.st_ino;
  Alcotest.(check int) "f has two names" 2 f.Unix.st_nlink;
  Alcotest.(check bool)
    "leaf2 is the link itself" true
    ((Unix.lstat (Filename.concat inside "leaf2")).Unix.st_kind = Unix.S_LNK);
  Alcotest.(check int)
    "outside file keeps one name" 1
    (Unix.lstat (Filename.concat base "outside")).Unix.st_nlink;
  check_outside base

let kind = function
  | Ok (Batch.Stat st) ->
      Fmt.str "%a" Eio.File.Stat.pp_kind st.Eio.File.Stat.kind
  | Ok Batch.Done -> "done"
  | Error (`Refused _) -> "refused"
  | Error (`Unix (code, _, _)) -> Unix.error_message code

let test_per_op_errors () =
  with_tree @@ fun base batch ->
  let inside = Filename.concat base "inside" in
  let results =
    Batch.run batch
      [
        Batch.Create { path = "a"; perm = 0o640; contents = "abc" };
        Batch.Create { path = "a"; perm = 0o640; contents = "zzzz" };
        Batch.Mkdir { path = "d"; perm = 0o755 };
        Batch.Create { path = "d/b"; perm = 0o751; contents = "hello" };
        Batch.Lstat "missing";
        Batch.Rename { src = "a"; dst = "d/c" };
        Batch.Symlink { path = "d/l"; target = "c" };
        Batch.Lstat "d/l";
        Batch.Unlink { path = "d"; dir = true };
        Batch.Lstat "d/b";
      ]
  in
  let ok = "done" in
  Alcotest.(check (list string))
    "each op answers for itself"
    [
      ok;
      Unix.error_message Unix.EEXIST;
      ok;
      ok;
      Unix.error_message Unix.ENOENT;
      ok;
      ok;
      "symbolic link";
      Unix.error_message Unix.ENOTEMPTY;
      "regular file";
    ]
    (List.map kind results);
  (match List.nth results 9 with
  | Ok (Batch.Stat st) ->
      Alcotest.(check int) "size of d/b" 5 (Optint.Int63.to_int st.size);
      Alcotest.(check int) "perm of d/b, umask not applied" 0o751 st.perm
  | _ -> Alcotest.fail "d/b: expected a stat");
  Alcotest.(check string)
    "the failed create left the first one's bytes" "abc"
    (read (Filename.concat inside "d/c"));
  Alcotest.(check string) "d/b" "hello" (read (Filename.concat inside "d/b"));
  Alcotest.(check string)
    "d/l" "c"
    (Unix.readlink (Filename.concat inside "d/l"));
  check_outside base

let test_one_hop () =
  with_tree @@ fun base batch ->
  let n = 256 in
  let ops =
    Batch.Mkdir { path = "d"; perm = 0o755 }
    :: List.init n (fun i ->
        Batch.Create
          {
            path = Fmt.str "d/f%03d" i;
            perm = 0o644;
            contents = string_of_int i;
          })
  in
  let before = Batch.hops () in
  let results = Batch.run batch ops in
  let after = Batch.hops () in
  Alcotest.(check int) "N + 1 operations, one hop" 1 (after - before);
  Alcotest.(check int)
    "every op succeeded" (n + 1)
    (List.length (List.filter Result.is_ok results));
  Alcotest.(check int)
    "every file written" n
    (Array.length (Sys.readdir (Filename.concat base "inside/d")))

(* A sweep answers as one run of the same lstats, in order, a missing path
   and a refused one among them, in a hop per run of 500 paths, four at most:
   2,100 paths are four hops, 600 two, 10 one. *)
let test_lstats () =
  with_tree @@ fun base batch ->
  Unix.mkdir (Filename.concat base "inside/d") 0o755;
  for i = 0 to 2099 do
    Out_channel.with_open_bin
      (Filename.concat base (Fmt.str "inside/d/f%04d" i))
      ignore
  done;
  let paths n =
    List.init n (fun i ->
        if i = 7 then "d/missing"
        else if i = 9 then "../outside"
        else Fmt.str "d/f%04d" i)
  in
  let answer = function
    | Ok (Batch.Stat st) -> Fmt.str "%Ld" st.ino
    | Ok Batch.Done -> "done"
    | Error e -> Fmt.str "%a" Batch.pp_error e
  in
  List.iter
    (fun (n, hops) ->
      let ps = paths n in
      let one = Batch.run batch (List.map (fun p -> Batch.Lstat p) ps) in
      let before = Batch.hops () in
      let swept = Batch.lstats batch ps in
      Alcotest.(check int)
        (Fmt.str "%d paths: hops" n)
        hops
        (Batch.hops () - before);
      Alcotest.(check (list string))
        (Fmt.str "%d paths: as one run" n)
        (List.map answer one) (List.map answer swept))
    [ (2100, 4); (600, 2); (10, 1) ]

(* [Batch.with_parent] lends the final leaf below held parents, on the
   native and the in-memory backend. *)

let ( / ) = Eio.Path.( / )
let require what b = Alcotest.(check bool) what true b

(* What a path names: its device and inode, not followed. *)
let identity p =
  let s = Eio.Path.stat ~follow:false p in
  (s.dev, s.ino)

let same (d, i) (d', i') = Int64.equal d d' && Int64.equal i i'

(* [fn root], [root] a fresh directory of the real file system. *)
let native fn =
  Holder.with_real_dir_env @@ fun _env dir ->
  Eio.Path.with_open_dir dir (fun root -> fn (root :> Eio.Fs.dir_ty Eio.Path.t))

(* [fn root], [root] the descriptorless in-memory file system. *)
let memory fn =
  Eio_mock.Backend.run @@ fun () ->
  Eio_fs.run @@ fun env -> fn env#fs

let is_open (op : Eio_fs.Chaos.Op.t) =
  match op.kind with `Open -> true | _ -> false

let io f = match f () with () -> false | exception Eio.Io _ -> true

let denied f =
  match f () with
  | () -> false
  | exception Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied _), _) -> true

(* The leaf a callback borrowed no longer reads once the callback ended. *)
let expired borrowed =
  match !borrowed with
  | None -> Alcotest.fail "the callback was not entered"
  | Some leaf ->
      require "the borrowed leaf expires"
        (match Eio.Path.load leaf with
        | _ -> false
        | exception (Eio.Io _ | Invalid_argument _) -> true)

(* The callback reaches the original leaf; its result and its exception pass
   through unchanged; the caller's root keeps its authority. *)
let pass_through ~path root =
  Eio.Path.save ~create:(`Exclusive 0o600) (root / path) "original";
  let original = identity (root / path) in
  let borrowed = ref None in
  let inspect leaf =
    borrowed := Some leaf;
    require "the leaf's identity" (same (identity leaf) original);
    Alcotest.(check string) "the leaf's content" "original" (Eio.Path.load leaf)
  in
  let token = ref "result" in
  let result =
    Eio_fs_unix.Batch.with_parent (root / path) (fun leaf ->
        inspect leaf;
        token)
  in
  require "the callback's result" (result == token);
  expired borrowed;
  borrowed := None;
  let marker = Failure (Bytes.to_string (Bytes.of_string "exception")) in
  require "the callback's exception"
    (match
       Eio_fs_unix.Batch.with_parent (root / path) (fun leaf ->
           inspect leaf;
           raise marker)
     with
    | _ -> false
    | exception (Failure _ as ex) -> ex == marker);
  expired borrowed;
  require "the caller's root keeps the leaf"
    (same (identity (root / path)) original);
  Alcotest.(check string)
    "the caller's root keeps the content" "original"
    (Eio.Path.load (root / path))

let direct_leaf root = pass_through ~path:"leaf" root

let refusals root =
  let called = ref false in
  let base, _ = root in
  List.iter
    (fun raw ->
      require
        ("an invalid path is refused: " ^ String.escaped raw)
        (io (fun () ->
             Eio_fs_unix.Batch.with_parent (base, raw) (fun _ -> called := true))))
    [
      "";
      "/parent/leaf";
      ".";
      "..";
      "parent/./leaf";
      "parent/../leaf";
      "parent//leaf";
      "parent/leaf\000";
    ];
  require "a missing parent is Not_found"
    (match
       Eio_fs_unix.Batch.with_parent (root / "missing/leaf") (fun _ ->
           called := true)
     with
    | () -> false
    | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> true);
  Eio.Path.save ~create:(`Exclusive 0o600) (root / "blocked") "blocked";
  Eio.Path.mkdir ~perm:0o700 (root / "outside");
  Eio.Path.save ~create:(`Exclusive 0o600) (root / "outside/leaf") "outside";
  Eio.Path.symlink ~link_to:"outside" (root / "link");
  List.iter
    (fun name ->
      require "a blocked parent is Permission_denied"
        (denied (fun () ->
             Eio_fs_unix.Batch.with_parent
               (root / (name ^ "/leaf"))
               (fun _ -> called := true))))
    [ "blocked"; "link" ];
  require "no refusal enters the callback" (not !called)

(* A final symlink is the leaf itself; a rename of a held parent cannot
   redirect the callback. *)
let held_parent root =
  Eio.Path.mkdir ~perm:0o700 (root / "parent");
  pass_through ~path:"parent/leaf" root;
  let original = identity (root / "parent/leaf") in
  Eio.Path.mkdir ~perm:0o700 (root / "outside");
  Eio.Path.save ~create:(`Exclusive 0o600) (root / "outside/leaf") "outside";
  let outside = identity (root / "outside/leaf") in
  Eio.Path.symlink ~link_to:"../outside/leaf" (root / "parent/final-link");
  let link = identity (root / "parent/final-link") in
  Eio_fs_unix.Batch.with_parent (root / "parent/final-link") (fun leaf ->
      require "a final link is its own leaf" (same (identity leaf) link));
  Eio_fs_unix.Batch.with_parent (root / "parent/leaf") (fun leaf ->
      Eio.Path.rename (root / "parent") (root / "held-original");
      Eio.Path.symlink ~link_to:"outside" (root / "parent");
      require "a renamed parent keeps the leaf" (same (identity leaf) original);
      Eio.Path.save ~create:`Never leaf "held write");
  Alcotest.(check string)
    "the write reached the held parent" "held write"
    (Eio.Path.load (root / "held-original/leaf"));
  require "the replacement's target is untouched"
    (same (identity (root / "outside/leaf")) outside
    && String.equal (Eio.Path.load (root / "outside/leaf")) "outside")

(* A parent replaced between its observation and its open is refused. *)
let swapped_parent root =
  Eio.Path.mkdir ~perm:0o700 (root / "observed");
  Eio.Path.save ~create:(`Exclusive 0o600) (root / "observed/leaf") "observed";
  let observed = identity (root / "observed/leaf") in
  let swapped = ref false in
  let schedule =
    Eio_fs.Chaos.Schedule.observing
      (fun (op : Eio_fs.Chaos.Op.t) ->
        if is_open op && String.equal op.path "observed" && not !swapped then begin
          swapped := true;
          Eio.Path.rename (root / "observed") (root / "observed-original");
          Eio.Path.mkdir ~perm:0o700 (root / "observed");
          Eio.Path.save ~create:(`Exclusive 0o600) (root / "observed/leaf")
            "replacement"
        end)
      Eio_fs.Chaos.Schedule.empty
  in
  let wrapped = Eio_fs.Chaos.wrap schedule root in
  let called = ref false in
  require "a swapped parent is refused"
    (denied (fun () ->
         Eio_fs_unix.Batch.with_parent (wrapped / "observed/leaf") (fun _ ->
             called := true)));
  require "the swap ran" !swapped;
  require "the refusal never enters the callback" (not !called);
  require "the original leaf is untouched"
    (same (identity (root / "observed-original/leaf")) observed
    && String.equal (Eio.Path.load (root / "observed-original/leaf")) "observed"
    )

(* The descriptorless backend's batch refuses a hard link without reopening
   its root, and leaves the source and no destination. *)
let memory_link_refusal root =
  Eio.Path.save ~create:(`Exclusive 0o600) (root / "source") "source";
  let before = identity (root / "source") in
  let empty_open = ref false in
  let schedule =
    Eio_fs.Chaos.Schedule.observing
      (fun (op : Eio_fs.Chaos.Op.t) ->
        if is_open op && String.equal op.path "" then empty_open := true)
      Eio_fs.Chaos.Schedule.empty
  in
  let wrapped = Eio_fs.Chaos.wrap schedule root in
  Eio.Switch.run (fun sw ->
      let batch = Eio_fs_unix.Batch.v ~sw wrapped in
      require "the link is refused"
        (match
           Eio_fs_unix.Batch.run batch
             [ Eio_fs_unix.Batch.Link { src = "source"; dst = "destination" } ]
         with
        | [ Error (`Refused _) ] -> true
        | _ -> false));
  require "the root is not reopened" (not !empty_open);
  require "the source is untouched"
    (same (identity (root / "source")) before
    && String.equal (Eio.Path.load (root / "source")) "source");
  require "no destination"
    (match Eio.Path.stat ~follow:false (root / "destination") with
    | _ -> false
    | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> true)

let both name fn =
  [
    Alcotest.test_case (name ^ ", native") `Quick (fun () -> native fn);
    Alcotest.test_case (name ^ ", in memory") `Quick (fun () -> memory fn);
  ]

let suite =
  ( "batch",
    [
      Alcotest.test_case "dot-dot is refused" `Quick test_dotdot;
      Alcotest.test_case "symlink component is refused" `Quick
        test_symlink_component;
      Alcotest.test_case "per-op errors" `Quick test_per_op_errors;
      Alcotest.test_case "link" `Quick test_link;
      Alcotest.test_case "one hop per batch" `Quick test_one_hop;
      Alcotest.test_case "a sweep's hops" `Quick test_lstats;
    ]
    @ List.concat
        [
          both "a direct leaf is borrowed" direct_leaf;
          both "a held parent's leaf is borrowed" held_parent;
          both "invalid and blocked paths are refused" refusals;
          both "a swapped parent is refused" swapped_parent;
          [
            Alcotest.test_case "an in-memory link is refused" `Quick (fun () ->
                memory memory_link_refusal);
          ];
        ] )
