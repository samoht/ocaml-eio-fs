open! Hermetic
module Rename = Rename

(* The directory-durability barrier. A backend with its own semantics registers
   [Dir_sync]; one that registers nothing gets the POSIX route, the directory
   opened read-only and its handle fsynced. Eio types [File.sync] as write-only
   but the POSIX backends build every descriptor from one read-write
   implementation, so the operation is probed from the handle. *)

type (_, _, _) Eio.Resource.pi +=
  | Dir_sync : ('t, 't -> path:string -> unit, [> `Dir_sync ]) Eio.Resource.pi

let dir_barrier (Eio.Resource.T (v, ops)) =
  Option.map (fun f -> f v) (Eio.Resource.get_opt ops Dir_sync)

(* A directory handle that cannot sync is a wiring error, loudly: silence
   here would silently lose durability. *)
let fsync_handle (Eio.Resource.T (v, ops)) =
  match Eio.Resource.get_opt ops Eio.File.Pi.Write with
  | Some (module W) -> W.sync v
  | None ->
      failwith
        "Eio_fs_sync.sync_dir: this backend's directory handle cannot sync; \
         register a Dir_sync barrier on the directory resource"

let sync_dir ((res, path) as p : _ Eio.Path.t) =
  match dir_barrier res with
  | Some barrier -> barrier ~path
  | None -> (
      Eio.Switch.run @@ fun sw ->
      match Eio.Path.open_in ~sw p with
      | handle -> fsync_handle handle
      | exception (Eio.Io _ as ex) ->
          let bt = Printexc.get_raw_backtrace () in
          Eio.Exn.reraise_with_context ex bt
            "syncing directory (backend registers no Dir_sync barrier)")

(* [Eio.Path.split] keeps the directory capability attached, where
   [Filename.dirname] would drop the confinement. A path with no parent is the
   root of the capability, so its barrier is its own. *)
let sync_parent p =
  match Eio.Path.split p with
  | Some (parent, _) -> sync_dir parent
  | None -> sync_dir p

(* Establish each traversed entry's durability, including an existing one:
   it may be visible after an earlier writer's barrier failed. The capability
   root is the caller's durable anchor; never ascend beyond it. *)
let rec mkdirs ?(exists_ok = false) ~perm p =
  let entry = Eio.Path.split p in
  let p =
    match entry with
    | None -> p
    | Some (parent, name) -> Eio.Path.(parent / name)
  in
  Option.iter
    (fun (parent, _) ->
      match Eio.Path.split parent with
      | None -> ()
      | Some _ -> mkdirs ~exists_ok:true ~perm parent)
    entry;
  (match Eio.Path.mkdir ~perm p with
  | () -> ()
  | exception Eio.Io (Eio.Fs.E (Already_exists _), _)
    when exists_ok && Eio.Path.kind ~follow:false p = `Directory ->
      ());
  sync_parent p

(* The file-data barrier. A file is itself the resource, so its operation takes
   no name. A registered barrier is answered whole: syncing the file behind it
   would be a barrier the wrapper never recorded. *)
type (_, _, _) Eio.Resource.pi +=
  | File_sync : ('t, 't -> unit, [> `File_sync ]) Eio.Resource.pi

let file_barrier (Eio.Resource.T (v, ops)) =
  Option.map (fun f () -> f v) (Eio.Resource.get_opt ops File_sync)

let sync_file file =
  match file_barrier file with
  | Some barrier -> barrier ()
  | None -> Eio.File.sync file

(* A backend whose files live in this process's heap admits no outside opener,
   so an in-process exclusion is the whole exclusion; it registers
   [Process_local]. Silence reads as admitting outside openers. *)
type (_, _, _) Eio.Resource.pi +=
  | Process_local : ('t, 't -> bool, [> `Process_local ]) Eio.Resource.pi

let is_process_local (Eio.Resource.T (v, ops)) =
  match Eio.Resource.get_opt ops Process_local with
  | Some admits -> admits v
  | None -> false

(* A wrapper hands out the files of its base wrapped as its opens wrap them;
   it registers [Adopt]. Silence reads as the backend's own directory, which
   hands a file out as it is. *)
type (_, _, _) Eio.Resource.pi +=
  | Adopt :
      ( 't,
        't ->
        path:string ->
        Eio.File.rw_ty Eio.Resource.t ->
        Eio.File.rw_ty Eio.Resource.t,
        [> `Adopt ] )
      Eio.Resource.pi

let adopt (Eio.Resource.T (v, ops), path) file =
  match Eio.Resource.get_opt ops Adopt with
  | Some adopt -> adopt v ~path file
  | None -> file

(* A backend that stores no modes has nothing a chmod could set; it registers
   [Modeless]. Silence reads as a backend that keeps the mode it is given. *)
type (_, _, _) Eio.Resource.pi +=
  | Modeless : ('t, 't -> bool, [> `Modeless ]) Eio.Resource.pi

let is_modeless (Eio.Resource.T (v, ops)) =
  match Eio.Resource.get_opt ops Modeless with
  | Some modeless -> modeless v
  | None -> false

type config = { durable : bool; perm : Eio.File.Unix_perm.t; max_bytes : int64 }

exception Limit_exceeded of { max_bytes : int64; attempted : int64 }

module Bounded_sink = struct
  type t = {
    sink : Eio.Flow.sink_ty Eio.Resource.t;
    max_bytes : int64;
    mutable written : int64;
  }

  let single_write t bufs =
    let requested =
      List.fold_left
        (fun n buf ->
          let len = Int64.of_int (Cstruct.length buf) in
          if Int64.compare n (Int64.sub Int64.max_int len) > 0 then
            Int64.max_int
          else Int64.add n len)
        0L bufs
    in
    let attempted =
      if Int64.compare t.written (Int64.sub Int64.max_int requested) > 0 then
        Int64.max_int
      else Int64.add t.written requested
    in
    if Int64.compare requested (Int64.sub t.max_bytes t.written) > 0 then
      raise (Limit_exceeded { max_bytes = t.max_bytes; attempted });
    let count = Eio.Flow.single_write t.sink bufs in
    t.written <- Int64.add t.written (Int64.of_int count);
    count

  (* A source's own buffers when it lends them; otherwise one buffer, of
     what the sink may still take and one byte more, so that a value past
     the limit is refused on its first read, up to 128 KiB: a value of a
     few hundred bytes, which most are, costs no 128 KiB buffer. *)
  let copy t ~src =
    let (Eio.Resource.T (s, ops)) = src in
    let module Src = (val Eio.Resource.get ops Eio.Flow.Pi.Source) in
    let rec write_all chunk =
      if not (Cstruct.is_empty chunk) then
        let written = single_write t [ chunk ] in
        write_all (Cstruct.shift chunk written)
    in
    let rsb =
      List.find_map
        (function Eio.Flow.Read_source_buffer f -> Some (f s) | _ -> None)
        Src.read_methods
    in
    try
      match rsb with
      | Some rsb ->
          while true do
            rsb (fun bufs ->
                List.fold_left
                  (fun n buf ->
                    write_all buf;
                    n + Cstruct.length buf)
                  0 bufs)
          done
      | None ->
          let left = Int64.sub t.max_bytes t.written in
          let size =
            if Int64.compare left 131_071L >= 0 then 131_072
            else max 1 (Int64.to_int left + 1)
          in
          let buf = Cstruct.create size in
          while true do
            let read = Eio.Flow.single_read src buf in
            write_all (Cstruct.sub buf 0 read)
          done
    with End_of_file -> ()
end

let bounded_sink ~max_bytes sink =
  let ops = Eio.Flow.Pi.sink (module Bounded_sink) in
  Eio.Resource.T (Bounded_sink.{ sink; max_bytes; written = 0L }, ops)

(* The per-process salt of [fresh_name], drawn from the system's entropy so two
   processes draw different names. No capability is handed here to draw it
   from, and it decides nothing: it only names a file, which the [`Exclusive]
   open claims. *)
let tmp_salt = Unsafe.Random.State.(bits (make_self_init ()))
let tmp_sequence = Atomic.make 0

let fresh_name stem =
  let n = Atomic.fetch_and_add tmp_sequence 1 in
  stem ^ ".tmp." ^ string_of_int tmp_salt ^ "." ^ string_of_int n

let fresh_tmp (dir, target) = (dir, fresh_name target)

let same_file (a : Eio.File.Stat.t) (b : Eio.File.Stat.t) =
  Int64.equal a.dev b.dev && Int64.equal a.ino b.ino

(* [with_temporary ~config ?seed ~owned tmp f] is [f] over the temporary [tmp],
   opened exclusively, or appended to once [seed] has created it, as
   clonefile(2) creates its destination; [owned] is set once [tmp] is this
   publication's. *)
let with_temporary ~config ?seed ~owned tmp f =
  let seeded = match seed with None -> false | Some seed -> seed tmp in
  if seeded then begin
    owned := true;
    Eio.Path.with_open_out ~append:true ~create:`Never tmp f
  end
  else
    Eio.Path.with_open_out ~create:(`Exclusive config.perm) tmp (fun file ->
        owned := true;
        f file)

let produce ~config ~requested_tmp ?seed ((dir, target) as path) write =
  let rec produce collisions =
    let tmp =
      match requested_tmp with Some tmp -> tmp | None -> fresh_tmp path
    in
    let tmp_resource, tmp_path = tmp in
    if tmp_resource == dir && String.equal tmp_path target then
      invalid_arg "Eio_fs_sync.publish: temporary and target must differ";
    let owned = ref false in
    let cleanup () =
      if !owned then
        Eio.Cancel.protect @@ fun () ->
        try Eio.Path.unlink tmp with Eio.Io _ -> ()
    in
    try
      let result =
        with_temporary ~config ?seed ~owned tmp (fun file ->
            let tmp_stat = Eio.File.stat file in
            (match Eio.Path.stat ~follow:false path with
            | target_stat when same_file tmp_stat target_stat ->
                invalid_arg
                  "Eio_fs_sync.publish: temporary and target are the same file"
            | _ -> ()
            | exception Eio.Io (Eio.Fs.E (Not_found _), _) -> ());
            (* The create's mode is narrowed by the umask; the published file
               carries exactly [config.perm], on a backend that keeps one. *)
            if
              (not (is_modeless tmp_resource))
              && not (Int.equal (tmp_stat.perm land 0o7777) config.perm)
            then Eio.Path.chmod ~follow:false ~perm:config.perm tmp;
            let result = write file in
            if config.durable then sync_file file;
            result)
      in
      (tmp, owned, cleanup, result)
    with
    | Eio.Io (Eio.Fs.E (Already_exists _), _) as e
      when Option.is_none requested_tmp && not !owned ->
        if collisions = 127 then raise e else produce (collisions + 1)
    | e ->
        cleanup ();
        raise e
  in
  produce 0

let check_config config =
  if Int64.compare config.max_bytes 0L < 0 then
    invalid_arg "Eio_fs_sync.publish: max_bytes must be non-negative"

(* Write a temporary, push its bytes to stable storage, rename it over the
   target, and barrier the target's directory. *)
let publish_file ~config ?(mode = `Replace) ?(rename = Rename.capability)
    ?tmp:requested_tmp ?seed path write =
  check_config config;
  let tmp, owned, cleanup, result =
    produce ~config ~requested_tmp ?seed path write
  in
  (try
     Eio.Cancel.protect @@ fun () ->
     (match mode with
     | `Replace -> Eio.Path.rename tmp path
     | `Exclusive -> Rename.exclusive rename tmp path);
     owned := false;
     if config.durable then sync_parent path
   with e ->
     cleanup ();
     raise e);
  result

let publish ~config ?mode ?rename ?tmp ?seed path write =
  publish_file ~config ?mode ?rename ?tmp ?seed path (fun file ->
      let sink = (file :> Eio.Flow.sink_ty Eio.Resource.t) in
      write (bounded_sink ~max_bytes:config.max_bytes sink))

(* Validate before creating a temporary. Subtract before comparing lengths,
   so an adversarial offset cannot wrap the end calculation. Disjoint ordered
   extents also bound total bytes written by the logical size. *)
let publish_sparse ~config ?mode ?rename ?tmp ~size_bytes path spans =
  check_config config;
  if Int64.compare size_bytes 0L < 0 then
    Fmt.invalid_arg "Eio_fs_sync.publish_sparse: negative logical size %Ld"
      size_bytes;
  if Int64.compare size_bytes (Optint.Int63.to_int64 Optint.Int63.max_int) > 0
  then
    Fmt.invalid_arg
      "Eio_fs_sync.publish_sparse: logical size %Ld exceeds file offsets"
      size_bytes;
  if Int64.compare size_bytes config.max_bytes > 0 then
    raise
      (Limit_exceeded { max_bytes = config.max_bytes; attempted = size_bytes });
  let rec validate previous = function
    | [] -> ()
    | (offset, data) :: rest ->
        let length = Int64.of_int (Cstruct.length data) in
        if Int64.compare offset previous < 0 then
          Fmt.invalid_arg
            "Eio_fs_sync.publish_sparse: extent at %Ld precedes prior end %Ld"
            offset previous;
        if
          Int64.compare offset size_bytes > 0
          || Int64.compare length (Int64.sub size_bytes offset) > 0
        then
          Fmt.invalid_arg
            "Eio_fs_sync.publish_sparse: %Ld-byte extent at %Ld exceeds \
             logical size %Ld"
            length offset size_bytes;
        validate (Int64.add offset length) rest
  in
  validate 0L spans;
  publish_file ~config ?mode ?rename ?tmp path (fun file ->
      Eio.File.truncate file (Optint.Int63.of_int64 size_bytes);
      List.iter
        (fun (offset, data) ->
          if not (Cstruct.is_empty data) then
            Eio.File.pwrite_all file
              ~file_offset:(Optint.Int63.of_int64 offset)
              [ data ])
        spans)

(* A string is its own ceiling. *)
let save ?(durable = true) ?(perm = 0o644) path s =
  let config = { durable; perm; max_bytes = Int64.of_int (String.length s) } in
  publish ~config path (fun sink -> Eio.Flow.copy_string s sink)

(* A crash part way through an append leaves the file's last line without its
   LF. Whatever follows it would be read as the end of that line, so the line
   is ended first: the torn bytes become a line of their own, which a reader
   refuses as it refuses any malformed one, and nothing written after them is
   lost with them. *)
let ends_torn path =
  Eio.Switch.run @@ fun sw ->
  match Eio.Path.open_in ~sw path with
  | exception Eio.Io (Eio.Fs.E (Not_found _), _) -> false
  | file ->
      let size = Optint.Int63.to_int (Eio.File.size file) in
      size > 0
      &&
      let last = Cstruct.create 1 in
      Eio.File.pread_exact file
        ~file_offset:(Optint.Int63.of_int (size - 1))
        [ last ];
      not (Char.equal (Cstruct.get_char last 0) '\n')

(* Read at most one block at a time, independent of the journal size. *)
let committed_end file =
  let block = Cstruct.create 4096 in
  let rec scan stop =
    if Optint.Int63.equal stop Optint.Int63.zero then stop
    else
      let len =
        if Optint.Int63.compare stop (Optint.Int63.of_int 4096) < 0 then
          Optint.Int63.to_int stop
        else 4096
      in
      let start = Optint.Int63.sub stop (Optint.Int63.of_int len) in
      Eio.File.pread_exact file ~file_offset:start [ Cstruct.sub block 0 len ];
      let rec find i =
        if i < 0 then scan start
        else if Char.equal (Cstruct.get_char block i) '\n' then
          Optint.Int63.add start (Optint.Int63.of_int (i + 1))
        else find (i - 1)
      in
      find (len - 1)
  in
  scan (Eio.File.size file)

let append_lines ?(durable = true) ?(perm = 0o644) ?(tail = `Preserve) path
    lines =
  List.iter
    (fun l ->
      if String.contains l '\n' then
        invalid_arg "Eio_fs_sync.append_lines: a line holds LF")
    lines;
  let exists =
    match Eio.Path.kind ~follow:true path with `Not_found -> false | _ -> true
  in
  let torn = exists && ends_torn path in
  let b = Buffer.create 256 in
  if torn && tail = `Preserve then Buffer.add_char b '\n';
  List.iter
    (fun l ->
      Buffer.add_string b l;
      Buffer.add_char b '\n')
    lines;
  if Buffer.length b > 0 || (torn && tail = `Discard) then begin
    Eio.Switch.run (fun sw ->
        let file =
          Eio.Path.open_out ~sw ~append:true ~create:(`If_missing perm) path
        in
        if torn && tail = `Discard then
          Eio.File.truncate file (committed_end file);
        Eio.Flow.copy_string (Buffer.contents b) file;
        if durable then sync_file file);
    if durable && not exists then sync_parent path
  end

(* A file opened read-only still names the inode fsync(2) flushes. A registered
   barrier answers first; the POSIX backends expose their sync on every handle,
   which is the route [fsync_handle] probes. *)
let sync_readable file =
  match file_barrier file with
  | Some barrier -> barrier ()
  | None -> fsync_handle file

(* Top down: a directory's barrier commits the entries naming its children, and
   commits nothing while the directory's own entry is not durable, so [dir]'s
   entry is committed before this runs and each subdirectory is walked after
   the barrier that committed it. A file's barrier commits its bytes. *)
let rec sync_tree dir =
  let subdirs =
    List.filter_map
      (fun name ->
        let child = Eio.Path.(dir / name) in
        match Eio.Path.kind ~follow:false child with
        | `Directory -> Some child
        | `Regular_file ->
            Eio.Switch.run (fun sw ->
                sync_readable (Eio.Path.open_in ~sw child));
            None
        | _ -> None)
      (Eio.Path.read_dir dir)
  in
  sync_dir dir;
  List.iter sync_tree subdirs

(* A generation is [.<name>.gen.<salt>.<n>]: hidden beside its pointer, and
   told from any other name by its suffix. *)
let generation_infix = ".gen."

let fresh_generation name =
  let n = Atomic.fetch_and_add tmp_sequence 1 in
  "." ^ name ^ generation_infix ^ string_of_int tmp_salt ^ "." ^ string_of_int n

let is_digits s i j =
  j > i
  &&
  let rec all k = k >= j || (s.[k] >= '0' && s.[k] <= '9' && all (k + 1)) in
  all i

(* The name a generation is the generation of, when [s] is one. *)
let generation_of s =
  let n = String.length s in
  let dot = try String.rindex s '.' with Not_found -> -1 in
  let infix = String.length generation_infix in
  let rec find i =
    if i < 1 then None
    else if String.sub s i infix = generation_infix then Some i
    else find (i - 1)
  in
  if
    n = 0
    || (not (Char.equal s.[0] '.'))
    || dot < 0
    || not (is_digits s (dot + 1) n)
  then None
  else
    match find (dot - infix - 1) with
    | Some i when i > 1 && is_digits s (i + infix) dot ->
        Some (String.sub s 1 (i - 1))
    | _ -> None

let is_generation s = Option.is_some (generation_of s)

(* A pointer target this publication owns: a sibling generation of the same
   name, never a path elsewhere a caller linked by hand. *)
let owned_generation ~name target =
  match generation_of target with
  | Some owner -> String.equal owner name
  | None -> false

type Eio.Exn.Backend.t += Changed_generation of string

let () =
  Eio.Exn.Backend.register_pp (fun ppf -> function
    | Changed_generation why ->
        Fmt.string ppf why;
        true
    | _ -> false)

let fail_generation_changed path before actual =
  Fmt.kstr
    (fun why ->
      raise (Eio.Fs.err (Eio.Fs.Permission_denied (Changed_generation why))))
    "generation %a was a %a inode %Ld:%Ld, now a %a inode %Ld:%Ld" Eio.Path.pp
    path Eio.File.Stat.pp_kind before.Eio.File.Stat.kind before.dev before.ino
    Eio.File.Stat.pp_kind actual.Eio.File.Stat.kind actual.dev actual.ino

(* Only an unreferenced generation owned by this publication reaches here.
   Grant its directories the permissions removal needs, without changing file
   modes or following a symbolic link. Re-rooting on the opened parent keeps
   every descendant within that capability. *)
let rec reclaim_entry path =
  match Eio.Path.stat ~follow:false path with
  | before when before.kind = `Directory ->
      if (not (is_modeless (fst path))) && before.perm land 0o700 <> 0o700 then
        Eio.Path.chmod ~follow:false ~perm:(before.perm lor 0o700) path;
      Eio.Path.with_subtree path (fun dir ->
          let actual = Eio.Path.stat ~follow:false dir in
          if (not (same_file before actual)) || actual.kind <> `Directory then
            fail_generation_changed path before actual;
          List.iter
            (fun name -> reclaim_entry Eio.Path.(dir / name))
            (Eio.Path.read_dir dir));
      Eio.Path.rmdir path
  | _ -> Eio.Path.unlink path
  | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> ()

let reclaim path =
  match Eio.Path.split path with
  | Some (parent, name) ->
      Eio.Path.with_subtree parent (fun parent ->
          reclaim_entry Eio.Path.(parent / name))
  | None ->
      invalid_arg "Eio_fs_sync.publish_generation: generation has no parent"

let discard p =
  Eio.Cancel.protect @@ fun () -> try reclaim p with Eio.Io _ -> ()

(* Stage a fresh sibling generation, commit it whole, rename a pointer to it
   over the published name, commit that, then reclaim the generation the old
   pointer named. *)
let publish_generation ~durable ?(perm = 0o755) path populate =
  let parent, name =
    match Eio.Path.split path with
    | Some split -> split
    | None ->
        invalid_arg "Eio_fs_sync.publish_generation: the root has no parent"
  in
  let previous =
    match Eio.Path.kind ~follow:false path with
    | `Not_found -> None
    | `Symbolic_link -> Some (Eio.Path.read_link path)
    | _ ->
        invalid_arg
          ("Eio_fs_sync.publish_generation: " ^ snd path
         ^ " is not a generation pointer")
  in
  let generation = fresh_generation name in
  let staged = Eio.Path.(parent / generation) in
  Eio.Path.mkdir ~perm staged;
  let result =
    try
      let result = populate staged in
      if durable then begin
        sync_dir parent;
        sync_tree staged
      end;
      result
    with e ->
      discard staged;
      raise e
  in
  let link = Eio.Path.(parent / fresh_name name) in
  (try
     Eio.Cancel.protect @@ fun () ->
     Eio.Path.symlink ~link_to:generation link;
     Eio.Path.rename link path
   with e ->
     Eio.Cancel.protect (fun () ->
         try Eio.Path.unlink link with Eio.Io _ -> ());
     discard staged;
     raise e);
  if durable then sync_dir parent;
  (match previous with
  | Some target when owned_generation ~name target ->
      reclaim Eio.Path.(parent / target)
  | Some _ | None -> ());
  result

module Lock = Lock

(* The raw target at [path], read without following it: [None] when there is
   no entry, and a refusal for an entry that is not a symbolic link. *)
let link_target path =
  match Eio.Path.kind ~follow:false path with
  | `Not_found -> Ok None
  | `Symbolic_link -> Ok (Some (Eio.Path.read_link path))
  | _ -> Error (`Invalid "the entry to replace is not a symbolic link")

(* The link is made under a fresh name and removed unless renamed into
   place, so a refusal or a raise leaves only what was there. *)
let stage_link ~durable ~expected ~link_to path =
  let parent, name =
    match Eio.Path.split path with
    | Some pair -> pair
    | None -> invalid_arg "Eio_fs_sync.publish_link: the root has no parent"
  in
  let stage = Eio.Path.(parent / fresh_name name) in
  let staged = ref false in
  Fun.protect
    ~finally:(fun () ->
      if !staged then Eio.Cancel.protect (fun () -> Eio.Path.unlink stage))
    (fun () ->
      Eio.Path.symlink ~link_to stage;
      staged := true;
      if durable then sync_parent stage;
      match link_target path with
      | Error e -> Error e
      | Ok actual when not (Option.equal String.equal actual expected) ->
          Error (`Changed actual)
      | Ok _ ->
          Eio.Cancel.protect (fun () ->
              Eio.Path.rename stage path;
              staged := false;
              if durable then sync_parent path);
          Ok ())

let publish_link ~durable ~lock ~expected ~link_to path =
  Lock.use lock @@ fun () ->
  if link_to = "" || String.contains link_to '\000' then
    Error (`Invalid "a symbolic link's target is empty or holds a NUL byte")
  else
    match link_target path with
    | Error e -> Error e
    | Ok actual when not (Option.equal String.equal actual expected) ->
        Error (`Changed actual)
    | Ok (Some actual) when String.equal actual link_to ->
        if durable then sync_parent path;
        Ok ()
    | Ok _ -> stage_link ~durable ~expected ~link_to path
