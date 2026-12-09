(* The calls relative to a directory descriptor (the *at family), each
   confined to one component and never following a symbolic link: {!Link}
   makes one per system-thread hop, {!Batch} many. *)

external open_dir_native : Unix.file_descr -> string -> Unix.file_descr
  = "caml_eio_fs_batch_open_dir"

external open_file_native : Unix.file_descr -> string -> Unix.file_descr
  = "caml_eio_fs_batch_open_file"

external put_native : Unix.file_descr -> string -> int -> string -> unit
  = "caml_eio_fs_batch_create"

external mkdir_native : Unix.file_descr -> string -> int -> unit
  = "caml_eio_fs_batch_mkdir"

external symlink_native : string -> Unix.file_descr -> string -> unit
  = "caml_eio_fs_batch_symlink"

external readlink_native : Unix.file_descr -> string -> string
  = "caml_eio_fs_batch_readlink"

external unlink_native : Unix.file_descr -> string -> bool -> unit
  = "caml_eio_fs_batch_unlink"

external rename_native :
  Unix.file_descr -> string -> Unix.file_descr -> string -> unit
  = "caml_eio_fs_batch_rename"

external link_native :
  Unix.file_descr -> string -> Unix.file_descr -> string -> unit
  = "caml_eio_fs_batch_link"

type raw_stat = {
  dev : int64;
  ino : int64;
  mode : int64;
  nlink : int64;
  uid : int64;
  gid : int64;
  rdev : int64;
  size : int64;
  blksize : int64;
  blocks : int64;
  atime : float;
  mtime : float;
  ctime : float;
}

external lstat_native : Unix.file_descr -> string -> raw_stat
  = "caml_eio_fs_batch_lstat"

let kind_of_mode mode =
  match mode land 0o170000 with
  | 0o040000 -> `Directory
  | 0o100000 -> `Regular_file
  | 0o120000 -> `Symbolic_link
  | 0o010000 -> `Fifo
  | 0o020000 -> `Character_special
  | 0o060000 -> `Block_device
  | 0o140000 -> `Socket
  | _ -> `Unknown

let stat_of_raw (r : raw_stat) : Eio.File.Stat.t =
  let mode = Int64.to_int r.mode in
  {
    dev = r.dev;
    ino = r.ino;
    kind = kind_of_mode mode;
    perm = mode land 0o7777;
    nlink = r.nlink;
    uid = r.uid;
    gid = r.gid;
    rdev = r.rdev;
    size = Optint.Int63.of_int64 r.size;
    blksize = r.blksize;
    blocks = r.blocks;
    atime = r.atime;
    mtime = r.mtime;
    ctime = r.ctime;
  }

let eio_unix_errors fn =
  match fn () with
  | value -> value
  | exception Unix.Unix_error (code, operation, argument) ->
      raise (Eio_unix.Err.v code operation argument)

let rec unwrapped_dir dir =
  match Eio_fs.Chaos.base_dir dir with
  | Some base -> unwrapped_dir base
  | None -> dir

let held_dir ~sw ~who path =
  let dir = fst (Eio.Path.open_dir ~sw path) in
  let file = Eio.Path.open_in ~sw (Eio.Path.of_dir (unwrapped_dir dir)) in
  match Eio_unix.Resource.fd_opt file with
  | Some fd -> fd
  | None -> invalid_arg (who ^ ": unsupported directory backend")
