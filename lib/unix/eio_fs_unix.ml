open Posix

external darwin_full_fsync : Unix.file_descr -> unit
  = "caml_eio_fs_darwin_full_fsync"

external lock_range_native : Unix.file_descr -> int -> int -> int -> unit
  = "caml_eio_fs_lock_range"

external range_locked_native : Unix.file_descr -> int -> int -> bool
  = "caml_eio_fs_range_locked"

external range_holder_native : Unix.file_descr -> int -> int -> int
  = "caml_eio_fs_range_holder"

let lock_range fd kind ~at ~len =
  let kind = match kind with `Read -> 0 | `Write -> 1 | `Unlock -> 2 in
  lock_range_native fd kind at len

let range_locked fd ~at ~len = range_locked_native fd at len

let range_holder fd ~at ~len =
  match range_holder_native fd at len with
  | -1 -> None
  | 0 -> Some None
  | pid -> Some (Some pid)

module Presence = struct
  type entry = { fd : Unix.file_descr; mutable holds : int }

  (* One descriptor a file for the process's life, by native name: closing
     any descriptor on the file would drop the process's locks on it. *)
  let entries : (string, entry) Hashtbl.t = Hashtbl.create 1
  let lock = Mutex.create ()

  let opened name =
    let open_ flags = Unix.openfile name (Unix.O_CLOEXEC :: flags) 0o644 in
    try open_ [ Unix.O_RDWR; Unix.O_CREAT ]
    with Unix.Unix_error ((Unix.EACCES | Unix.EROFS | Unix.EPERM), _, _) ->
      open_ [ Unix.O_RDONLY ]

  let entry file =
    let name = Eio.Path.native_exn file in
    match Hashtbl.find_opt entries name with
    | Some e -> Some e
    | None -> (
        match opened name with
        | fd ->
            let e = { fd; holds = 0 } in
            Hashtbl.replace entries name e;
            Some e
        | exception Unix.Unix_error _ -> None)

  let set e kind =
    try lock_range e.fd kind ~at:(Unix.getpid ()) ~len:1
    with Unix.Unix_error _ -> ()

  let hold ~sw file =
    Mutex.protect lock (fun () ->
        match entry file with
        | None -> ()
        | Some e ->
            if e.holds = 0 then set e `Read;
            e.holds <- e.holds + 1;
            Eio.Switch.on_release sw (fun () ->
                Mutex.protect lock (fun () ->
                    e.holds <- e.holds - 1;
                    if e.holds = 0 then set e `Unlock)))

  let held file pid =
    Mutex.protect lock (fun () ->
        match entry file with
        | None -> false
        | Some e when pid = Unix.getpid () -> e.holds > 0
        | Some e -> (
            match range_holder e.fd ~at:pid ~len:1 with
            | Some _ -> true
            | None -> false
            | exception Unix.Unix_error _ -> false))
end

external pread_native : Unix.file_descr -> int -> bytes -> int -> int -> int
  = "caml_eio_fs_pread"

let pread fd ~file_offset buf ~pos ~len =
  if file_offset < 0 || pos < 0 || len < 0 || pos > Bytes.length buf - len then
    invalid_arg "Eio_fs_unix.pread";
  pread_native fd file_offset buf pos len

external pread_cached_native :
  Unix.file_descr -> int -> bytes -> int -> int -> int
  = "caml_eio_fs_pread_cached"

let pread_cached fd ~file_offset buf ~pos ~len =
  if file_offset < 0 || pos < 0 || len < 0 || pos > Bytes.length buf - len then
    invalid_arg "Eio_fs_unix.pread_cached";
  pread_cached_native fd file_offset buf pos len

external pwrite_native : Unix.file_descr -> int -> string -> int -> int -> int
  = "caml_eio_fs_pwrite"

let pwrite fd ~file_offset buf ~pos ~len =
  if file_offset < 0 || pos < 0 || len < 0 || pos > String.length buf - len then
    invalid_arg "Eio_fs_unix.pwrite";
  pwrite_native fd file_offset buf pos len

module type POSITIONED = sig
  type t

  val pread : t -> file_offset:int -> bytes -> pos:int -> len:int -> int
  val pread_cached : t -> file_offset:int -> bytes -> pos:int -> len:int -> int
  val pwrite : t -> file_offset:int -> string -> pos:int -> len:int -> int
end

type (_, _, _) Eio.Resource.pi +=
  | Positioned :
      ( 't,
        (module POSITIONED with type t = 't),
        [> `Positioned ] )
      Eio.Resource.pi

let full_fsync fd =
  if not (is_darwin ()) then retry_eintr Unix.fsync fd
  else
    match retry_eintr darwin_full_fsync fd with
    | () -> ()
    | exception
        Unix.Unix_error ((Unix.EOPNOTSUPP | Unix.EINVAL | Unix.ENOTTY), _, _) ->
        (* Some filesystems cannot flush a drive cache. Fall back to the
           strongest barrier that volume offers, matching SQLite's practice. *)
        retry_eintr Unix.fsync fd

type statvfs = {
  block_size : int64;
  total_blocks : int64;
  free_blocks : int64;
  available_blocks : int64;
  transfer_size : int64;
}

external statvfs_native : string -> statvfs = "caml_eio_fs_statvfs"

let statvfs path =
  let native = Eio.Path.native_exn path in
  Eio_unix.run_in_systhread ~label:"eio-fs-statvfs" @@ fun () ->
  statvfs_native native

external volume_used_native : string -> int64 = "caml_eio_fs_volume_used"

let volume_used path =
  let native = Eio.Path.native_exn path in
  Eio_unix.run_in_systhread ~label:"eio-fs-volume-used" @@ fun () ->
  volume_used_native native

type space = { free : int64; used : int64 }

let space path =
  let s = statvfs path in
  { free = Int64.mul s.available_blocks s.block_size; used = volume_used path }

external clone_native : string -> string -> bool = "caml_eio_fs_clone_tree"

let clone_tree src dst =
  let src = Eio.Path.native_exn src and dst = Eio.Path.native_exn dst in
  Eio_unix.run_in_systhread ~label:"eio-fs-clone-tree" @@ fun () ->
  clone_native src dst

(* A clone, else a hard link; a [dst] there already replaced by a
   rename. *)
let place src dst =
  let put dst = if not (clone_native src dst) then Unix.link src dst in
  match put dst with
  | () -> ()
  | exception Unix.Unix_error (Unix.EEXIST, _, _) ->
      let tmp = dst ^ ".clone" in
      (try Unix.unlink tmp with Unix.Unix_error (Unix.ENOENT, _, _) -> ());
      put tmp;
      Unix.rename tmp dst

let rec mkdir_p d =
  match Unix.mkdir d 0o755 with
  | () -> ()
  | exception Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
      mkdir_p (Filename.dirname d);
      mkdir_p d

let clone_files pairs =
  let pairs =
    List.map
      (fun (src, dst) -> (Eio.Path.native_exn src, Eio.Path.native_exn dst))
      pairs
  in
  let dirs = Hashtbl.create 64 in
  List.iter
    (fun (_, dst) -> Hashtbl.replace dirs (Filename.dirname dst) ())
    pairs;
  Eio_unix.run_in_systhread ~label:"eio-fs-clone-files" @@ fun () ->
  Hashtbl.iter (fun d () -> mkdir_p d) dirs;
  List.iter (fun (src, dst) -> place src dst) pairs

(* [f] of a descriptor on [path] opened to read, closed after. *)
let with_fd path f =
  let fd = Unix.openfile path [ Unix.O_RDONLY; Unix.O_CLOEXEC ] 0 in
  Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> f fd)

(* Each file's data pushed to the device, then the device's cache flushed
   once: on Darwin a full sync of each costs a flush of the whole cache. *)
let durable paths =
  List.iter (fun p -> with_fd p (fun fd -> retry_eintr Unix.fsync fd)) paths;
  match paths with [] -> () | p :: _ -> with_fd p full_fsync

let publish_files moves =
  let moves =
    List.map
      (fun (tmp, dst) -> (Eio.Path.native_exn tmp, Eio.Path.native_exn dst))
      moves
  in
  let dirs = Hashtbl.create 64 in
  List.iter
    (fun (_, dst) -> Hashtbl.replace dirs (Filename.dirname dst) ())
    moves;
  Eio_unix.run_in_systhread ~label:"eio-fs-publish-files" @@ fun () ->
  durable (List.map fst moves);
  Hashtbl.iter (fun d () -> mkdir_p d) dirs;
  List.iter (fun (tmp, dst) -> Unix.rename tmp dst) moves;
  (* each directory, and the one above that holds its name *)
  let synced = Hashtbl.copy dirs in
  Hashtbl.iter (fun d () -> Hashtbl.replace synced (Filename.dirname d) ()) dirs;
  durable (Hashtbl.fold (fun d () acc -> d :: acc) synced [])

let remove_files paths =
  let paths = List.map Eio.Path.native_exn paths in
  Eio_unix.run_in_systhread ~label:"eio-fs-remove-files" @@ fun () ->
  let dirs = Hashtbl.create 64 in
  List.iter
    (fun p ->
      match Unix.unlink p with
      | () -> Hashtbl.replace dirs (Filename.dirname p) ()
      | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ())
    paths;
  durable (Hashtbl.fold (fun d () acc -> d :: acc) dirs [])

let clone_trees src dst names =
  let undo =
    List.iter (fun n ->
        try Eio.Path.rmtree ~missing_ok:true Eio.Path.(dst / n)
        with Eio.Io _ -> ())
  in
  let rec go cloned = function
    | [] -> true
    | n :: rest -> (
        match
          Option.iter
            (fun (parent, _) ->
              Eio.Path.mkdirs ~exists_ok:true ~perm:0o755 parent)
            (Eio.Path.split Eio.Path.(dst / n));
          clone_tree Eio.Path.(src / n) Eio.Path.(dst / n)
        with
        | true -> go (n :: cloned) rest
        | false | (exception (Unix.Unix_error _ | Eio.Io _)) ->
            undo (n :: cloned);
            false)
  in
  go [] names

let rec grant_owner p =
  match Eio.Path.stat ~follow:false p with
  | { kind = `Directory; perm; _ } -> (
      (if perm land 0o700 <> 0o700 then
         try Eio.Path.chmod ~follow:false ~perm:(perm lor 0o700) p
         with Eio.Io _ -> ());
      match Eio.Path.read_dir p with
      | names -> List.iter (fun n -> grant_owner Eio.Path.(p / n)) names
      | exception Eio.Io _ -> ())
  | _ | (exception Eio.Io _) -> ()

let grant_owners dir names =
  List.iter (fun n -> grant_owner Eio.Path.(dir / n)) names

let granting p f =
  match f () with
  | Ok _ as ok -> ok
  | Error _ ->
      grant_owner p;
      f ()

let rec revoke_writes p =
  let stat = Eio.Path.stat ~follow:false p in
  (match stat.kind with
  | `Symbolic_link | `Regular_file -> ()
  | `Directory ->
      List.iter (fun n -> revoke_writes Eio.Path.(p / n)) (Eio.Path.read_dir p)
  | _ ->
      Fmt.failwith "%a is not a file, directory or symbolic link" Eio.Path.pp p);
  if stat.kind <> `Symbolic_link && stat.perm land 0o222 <> 0 then
    Eio.Path.chmod ~follow:false ~perm:(stat.perm land lnot 0o222) p

type extent = { logical : int64; physical : int64; length : int64 }

external seek_data_native : Unix.file_descr -> int64 -> int64 option
  = "caml_eio_fs_seek_data"

external seek_hole_native : Unix.file_descr -> int64 -> int64 option
  = "caml_eio_fs_seek_hole"

external extents_native :
  Unix.file_descr -> int64 -> int64 -> int -> extent list
  = "caml_eio_fs_extents"

(* Each runs on a system thread whose stub releases the runtime system around
   the syscall. The hop has a price, which is why the extent map takes a batch:
   one hop per batch covers many extents where one hop each would spend the
   time in scheduling alone. *)
let seek_data fd offset =
  Eio_unix.run_in_systhread ~label:"eio-fs-seek-data" @@ fun () ->
  seek_data_native fd offset

let seek_hole fd offset =
  Eio_unix.run_in_systhread ~label:"eio-fs-seek-hole" @@ fun () ->
  seek_hole_native fd offset

let extents fd ~offset ~length ~max =
  Eio_unix.run_in_systhread ~label:"eio-fs-extents" @@ fun () ->
  extents_native fd offset length max

(* A registered barrier keeps its own semantics; a plain POSIX directory is
   opened through the capability the path carries -- so a name a link has taken
   is refused rather than fsynced instead of the caller's directory -- and
   pushed through to stable storage off the calling fiber's thread. A handle
   with no descriptor takes the portable barrier. *)
let held_dir ~sw dir = At.held_dir ~sw ~who:"Eio_fs_unix.held_dir" dir

let sync_dir ((res, path) as p : _ Eio.Path.t) =
  match Eio_fs_sync.dir_barrier res with
  | Some barrier -> barrier ~path
  | None -> (
      Eio.Switch.run @@ fun sw ->
      let handle = Eio.Path.open_in ~sw p in
      match Eio_unix.Resource.fd_opt handle with
      | None -> Eio_fs_sync.sync_dir p
      | Some fd ->
          Eio_unix.Fd.use_exn "eio-fs-sync-dir" fd @@ fun fd ->
          Eio_unix.run_in_systhread ~label:"eio-fs-sync-dir" @@ fun () ->
          full_fsync fd)

(* The registration is asked before the descriptor: a descriptor a wrapper
   carries over is a second way past the wrapper, so a barrier taken on it is
   one the wrapper never saw. A file with neither a registration nor a
   descriptor takes the portable barrier, its own sync. *)
let sync_file file =
  match Eio_fs_sync.file_barrier file with
  | Some barrier -> barrier ()
  | None -> (
      match Eio_unix.Resource.fd_opt file with
      | None -> Eio_fs_sync.sync_file file
      | Some fd ->
          Eio_unix.Fd.use_exn "eio-fs-sync-file" fd @@ fun fd ->
          Eio_unix.run_in_systhread ~label:"eio-fs-sync-file" @@ fun () ->
          full_fsync fd)

external rename_exclusive_at :
  Unix.file_descr -> string -> Unix.file_descr -> string -> unit
  = "caml_eio_fs_rename_exclusive"

module Inline = Inline

(* [path]'s parent directory, held as the authority for the call on its file
   name, with that name. *)
let held_parent ~sw ~who path =
  match Eio.Path.split path with
  | Some (parent, name) when name <> "" && name <> "." && name <> ".." ->
      (At.held_dir ~sw ~who parent, name)
  | _ -> invalid_arg (who ^ ": expected a file name")

module Exclusive_rename = struct
  type t = unit

  let rename () source target =
    let who = "Eio_fs_unix.exclusive_rename" in
    Eio.Switch.run @@ fun sw ->
    let source_fd, source_name = held_parent ~sw ~who source in
    let target_fd, target_name = held_parent ~sw ~who target in
    At.eio_unix_errors @@ fun () ->
    Eio_unix.Fd.use_exn "exclusive rename source" source_fd @@ fun source_fd ->
    Eio_unix.Fd.use_exn "exclusive rename target" target_fd @@ fun target_fd ->
    Eio_unix.run_in_systhread ~label:"exclusive rename" @@ fun () ->
    rename_exclusive_at source_fd source_name target_fd target_name
end

module Rename_backend = Eio_fs_sync.Rename.Make (Exclusive_rename)

let exclusive_rename = Rename_backend.v ()

let link ~existing path =
  let who = "Eio_fs_unix.link" in
  Eio.Switch.run @@ fun sw ->
  let existing_fd, existing_name = held_parent ~sw ~who existing in
  let fd, name = held_parent ~sw ~who path in
  At.eio_unix_errors @@ fun () ->
  Eio_unix.Fd.use_exn "link existing" existing_fd @@ fun existing_fd ->
  Eio_unix.Fd.use_exn "link" fd @@ fun fd ->
  Eio_unix.run_in_systhread ~label:"link" @@ fun () ->
  At.link_native existing_fd existing_name fd name

(* A time as utimensat(2) takes it: UTIME_OMIT, UTIME_NOW or a time. *)
type native_time = Omit | Now | At of float

external set_times_native :
  Unix.file_descr -> string -> native_time -> native_time -> unit
  = "caml_eio_fs_set_times"

let native_time = function
  | None -> Omit
  | Some `Now -> Now
  | Some (`At t) -> At t

let set_times ?atime ?mtime path =
  let who = "Eio_fs_unix.set_times" in
  Eio.Switch.run @@ fun sw ->
  let fd, name = held_parent ~sw ~who path in
  At.eio_unix_errors @@ fun () ->
  Eio_unix.Fd.use_exn "set_times" fd @@ fun fd ->
  Eio_unix.run_in_systhread ~label:"set times" @@ fun () ->
  set_times_native fd name (native_time atime) (native_time mtime)

external mkfifo_native : Unix.file_descr -> string -> int -> unit
  = "caml_eio_fs_mkfifo"

let mkfifo ~perm path =
  let who = "Eio_fs_unix.mkfifo" in
  Eio.Switch.run @@ fun sw ->
  let fd, name = held_parent ~sw ~who path in
  At.eio_unix_errors @@ fun () ->
  Eio_unix.Fd.use_exn "mkfifo" fd @@ fun fd ->
  Eio_unix.run_in_systhread ~label:"mkfifo" @@ fun () ->
  mkfifo_native fd name perm

(* What faccessat(2) answers for one name: 0 granted, 1 refused, 2 a
   symbolic link, left to the caller to resolve through the capability. *)
external access_native : Unix.file_descr -> string -> int -> int
  = "caml_eio_fs_access"

(* The links one resolution follows before it fails, as the kernel's
   MAXSYMLINKS on Linux. *)
let max_follows = 40

let access_bits =
  List.fold_left
    (fun bits -> function
      | `Read -> bits lor 1 | `Write -> bits lor 2 | `Execute -> bits lor 4)
    0

(* A file access(2) cannot reach answers false: absent, beneath a missing
   or unsearchable parent, or beneath a parent that is no directory. A
   capability's refusal is no kernel EACCES and raises. *)
let unreached = function
  | Eio.Fs.E (Not_found _) -> true
  | Eio.Fs.E (Permission_denied (Eio_unix.Unix_error (Unix.EACCES, _, _))) ->
      true
  | Eio.Exn.X (Eio_unix.Unix_error (Unix.ENOTDIR, _, _)) -> true
  | _ -> false

let access modes path =
  let who = "Eio_fs_unix.access" in
  let bits = access_bits modes in
  let rec probe follows path =
    let answer =
      Eio.Switch.run @@ fun sw ->
      let fd, name = held_parent ~sw ~who path in
      At.eio_unix_errors @@ fun () ->
      Eio_unix.Fd.use_exn "access" fd @@ fun fd ->
      Eio_unix.run_in_systhread ~label:"access" @@ fun () ->
      match access_native fd name bits with
      | 0 -> `Granted
      | 1 -> `Refused
      | _ -> `Link (At.readlink_native fd name)
    in
    match answer with
    | `Granted -> true
    | `Refused -> false
    | `Link _ when follows = 0 ->
        raise
          (Eio_unix.Err.v Unix.ELOOP "access" (Fmt.str "%a" Eio.Path.pp path))
    | `Link target -> (
        match Eio.Path.split path with
        | Some (parent, _) -> probe (follows - 1) Eio.Path.(parent / target)
        | None -> invalid_arg (who ^ ": expected a file name"))
  in
  match probe max_follows path with
  | answer -> answer
  | exception Eio.Io (err, _) when unreached err -> false

type Eio.Exn.Backend.t += Outside_capability = Realpath.Outside_capability

let realpath = Realpath.resolve

external open_terminal_native : Unix.file_descr -> string -> Unix.file_descr
  = "caml_eio_fs_open_terminal"

(* The open runs on the domain, as eio_posix's own does: O_NONBLOCK keeps it
   from waiting on the device, and a descriptor opened in a system thread
   whose fiber is cancelled meanwhile would be lost. A final link is read and
   its target resolved again from the link's parent through the capability. *)
let open_terminal ~sw path =
  let who = "Eio_fs_unix.open_terminal" in
  let rec resolve follows path =
    let opened =
      Eio.Switch.run @@ fun parent_sw ->
      let dir, name = held_parent ~sw:parent_sw ~who path in
      At.eio_unix_errors @@ fun () ->
      Eio_unix.Fd.use_exn "open_terminal" dir @@ fun dir ->
      match open_terminal_native dir name with
      | fd -> `Fd fd
      | exception (Unix.Unix_error ((ELOOP | EMLINK), _, _) as e) -> (
          match At.readlink_native dir name with
          | target -> `Link target
          | exception Unix.Unix_error _ -> raise e)
    in
    match opened with
    | `Fd fd -> fd
    | `Link _ when follows = max_follows ->
        raise (Eio_unix.Err.v ELOOP "openat" (Fmt.str "%a" Eio.Path.pp path))
    | `Link target -> (
        match Eio.Path.split path with
        | Some (parent, _) -> resolve (follows + 1) Eio.Path.(parent / target)
        | None -> invalid_arg (who ^ ": expected a file name"))
  in
  let fd = resolve 0 path in
  match Eio.Switch.check sw with
  | () ->
      (Eio_unix.File.import_rw ~sw ~close_unix:true fd
        :> Eio_unix.File.rw_ty Eio.Resource.t)
  | exception e ->
      (try Unix.close fd with Unix.Unix_error _ -> ());
      raise e

module Link = Link
include Lock

let lock_section = Rendezvous.section

(* {1 Extended attributes} *)

external llistxattr : string -> string = "caml_eio_fs_llistxattr"
external lgetxattr : string -> string -> string = "caml_eio_fs_lgetxattr"

external lsetxattr : string -> string -> string -> unit
  = "caml_eio_fs_lsetxattr"

(* The kernel lists names as a run of NUL-terminated strings. *)
let names_of_list s =
  String.split_on_char '\000' s |> List.filter (fun n -> n <> "")

let xattrs path =
  let native = Eio.Path.native_exn path in
  Eio_unix.run_in_systhread ~label:"eio-fs-xattrs" @@ fun () ->
  names_of_list (llistxattr native)
  |> List.sort String.compare
  |> List.map (fun name -> (name, lgetxattr native name))

let set_xattr path name v =
  let native = Eio.Path.native_exn path in
  Eio_unix.run_in_systhread ~label:"eio-fs-set-xattr" @@ fun () ->
  lsetxattr native name v

module Batch = Batch

type removed = { entries : int; bytes : int; refused : string list }

(* A removal under way: a directory goes in hops of its own, its entries
   stated in one and unlinked in the next, so a tree costs a few hops per
   directory whatever each holds, and the hops of a tree's directories run at
   once, [workers] at a time. A cancellation ends it at the next hop. *)
type removal = {
  root : Eio.Fs.dir_ty Eio.Path.t;
  grant : bool;
  workers : Eio.Semaphore.t;
  mutable entries : int;
  mutable bytes : int;
  mutable refusals : string list;  (** Newest first. *)
}

let refuse r p why =
  r.refusals <- Fmt.str "remove %a: %s" Eio.Path.pp p why :: r.refusals;
  false

let refuse_io r p err = refuse r p (Fmt.str "%a" Eio.Exn.pp_err err)

let hop r f =
  Eio.Semaphore.acquire r.workers;
  Fun.protect ~finally:(fun () -> Eio.Semaphore.release r.workers) f

let counted r size =
  r.entries <- r.entries + 1;
  r.bytes <- r.bytes + size

let granted r p perm =
  if r.grant && perm land 0o700 <> 0o700 then
    Eio.Path.chmod ~follow:false ~perm:(perm lor 0o700) p

(* Whether the failure of [rel] is an entry gone meanwhile; one that is not
   is refused. *)
let gone r rel = function
  | `Unix (Unix.ENOENT, _, _) -> true
  | e -> refuse r Eio.Path.(r.root / rel) (Fmt.str "%a" Batch.pp_error e)

(* The directories and the other entries of [paths], stated in one hop, and
   whether no statement was refused. *)
let stated r b paths =
  let stats =
    hop r @@ fun () -> Batch.run b (List.map (fun p -> Batch.Lstat p) paths)
  in
  List.fold_left2
    (fun (dirs, files, clear) p -> function
      | Ok (Batch.Stat { kind = `Directory; perm; _ }) ->
          ((p, perm) :: dirs, files, clear)
      | Ok (Batch.Stat { size; _ }) ->
          (dirs, (p, Optint.Int63.to_int size) :: files, clear)
      | Ok Batch.Done -> (dirs, files, clear)
      | Error e -> (dirs, files, gone r p e && clear))
    ([], [], true) paths stats

(* Whether [files], each with its size, went, in one hop. *)
let unlinked r b files =
  let unlinks =
    hop r @@ fun () ->
    Batch.run b
      (List.map (fun (p, _) -> Batch.Unlink { path = p; dir = false }) files)
  in
  List.fold_left2
    (fun clear (p, size) -> function
      | Ok _ ->
          counted r size;
          clear
      | Error e -> gone r p e && clear)
    true files unlinks

let removed_dir r b rel =
  match
    hop r @@ fun () -> Batch.run b [ Batch.Unlink { path = rel; dir = true } ]
  with
  | [ Ok _ ] ->
      counted r 0;
      true
  | [ Error e ] -> gone r rel e
  | _ -> invalid_arg "Eio_fs_unix.remove_tree: one result per operation"

(* Whether nothing is left of the entries [paths]: those that are no directory
   first, then the others, all at once. *)
let rec removed_entries r b paths =
  let dirs, files, clear = stated r b paths in
  let clear = unlinked r b files && clear in
  List.for_all Fun.id (Eio.Fiber.List.map (removed_tree r b) dirs) && clear

and removed_tree r b (rel, perm) =
  let dir = Eio.Path.(r.root / rel) in
  match
    granted r dir perm;
    hop r @@ fun () -> Eio.Path.read_dir dir
  with
  | exception Eio.Io (Eio.Fs.E (Not_found _), _) -> true
  | exception Eio.Io (err, _) -> refuse_io r dir err
  | names ->
      removed_entries r b (List.map (fun n -> rel ^ "/" ^ n) names)
      && removed_dir r b rel

let remove_tree ?(grant = false) ?(keep_root = false) ?last
    (path : [> Eio.Fs.dir_ty ] Eio.Path.t) =
  let root = (path :> Eio.Fs.dir_ty Eio.Path.t) in
  let r =
    {
      root;
      grant;
      workers = Eio.Semaphore.make Batch.hops_at_once;
      entries = 0;
      bytes = 0;
      refusals = [];
    }
  in
  let contents sw =
    let b = Batch.v ~sw root in
    let first, last =
      List.partition (fun n -> Some n <> last) (Eio.Path.read_dir root)
    in
    removed_entries r b first && removed_entries r b last
  in
  (match
     match Eio.Path.stat ~follow:false root with
     | { kind = `Directory; perm; _ } ->
         granted r root perm;
         if Eio.Switch.run contents && not keep_root then (
           Eio.Path.rmdir root;
           counted r 0)
     | _ when keep_root -> ignore (refuse r root "not a directory")
     | { size; _ } ->
         Eio.Path.unlink root;
         counted r (Optint.Int63.to_int size)
   with
  | () | (exception Eio.Io (Eio.Fs.E (Not_found _), _)) -> ()
  | exception Eio.Io (err, _) -> ignore (refuse_io r root err));
  { entries = r.entries; bytes = r.bytes; refused = List.rev r.refusals }

let remove_tree_exn ?grant ?last path =
  match (remove_tree ?grant ?last path).refused with
  | [] -> ()
  | refused -> failwith (String.concat "; " refused)

let unix_error = function
  | Eio.Io
      ( ( Eio.Exn.X (Eio_unix.Unix_error (code, call, arg))
        | Eio.Fs.E
            ( Already_exists (Eio_unix.Unix_error (code, call, arg))
            | Not_found (Eio_unix.Unix_error (code, call, arg))
            | Permission_denied (Eio_unix.Unix_error (code, call, arg)) ) ),
        _ )
  | Unix.Unix_error (code, call, arg) ->
      Some (code, call, arg)
  | _ -> None

let error_message e =
  match unix_error e with
  | Some (code, _, _) -> Unix.error_message code
  | None -> (
      match e with
      | Eio.Io (Eio.Fs.E File_too_large, _) -> Unix.error_message EFBIG
      | Eio.Io (Eio.Fs.E Symlink, _) -> Unix.error_message ELOOP
      | Eio.Io (Eio.Fs.E (Already_exists _), _) -> Unix.error_message EEXIST
      | Eio.Io (Eio.Fs.E (Not_found _), _) -> Unix.error_message ENOENT
      | Eio.Io (Eio.Fs.E (Permission_denied _), _) -> Unix.error_message EACCES
      | e -> Printexc.to_string e)
