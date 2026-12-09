(** The calls relative to a directory descriptor (the *at family), each confined
    to one component and never following a symbolic link: {!Eio_fs_unix.Link}
    makes one per system-thread hop, {!Eio_fs_unix.Batch} many. *)

external open_dir_native : Unix.file_descr -> string -> Unix.file_descr
  = "caml_eio_fs_batch_open_dir"
(** [open_dir_native dir name] opens the directory [name] beneath [dir], never
    following a link. *)

external open_file_native : Unix.file_descr -> string -> Unix.file_descr
  = "caml_eio_fs_batch_open_file"
(** [open_file_native dir name] opens the regular file [name] beneath [dir] to
    read, never following a link. *)

external put_native : Unix.file_descr -> string -> int -> string -> unit
  = "caml_eio_fs_batch_create"
(** [put_native dir name perm contents] creates [name] beneath [dir] with
    [perm], holding [contents]. *)

external mkdir_native : Unix.file_descr -> string -> int -> unit
  = "caml_eio_fs_batch_mkdir"
(** [mkdir_native dir name perm] makes the directory [name] beneath [dir]. *)

external symlink_native : string -> Unix.file_descr -> string -> unit
  = "caml_eio_fs_batch_symlink"
(** [symlink_native target dir name] makes [name] beneath [dir] a link to
    [target]. *)

external readlink_native : Unix.file_descr -> string -> string
  = "caml_eio_fs_batch_readlink"
(** [readlink_native dir name] is the target of the link [name] beneath [dir].
*)

external unlink_native : Unix.file_descr -> string -> bool -> unit
  = "caml_eio_fs_batch_unlink"
(** [unlink_native dir name is_dir] removes [name] beneath [dir], a directory
    when [is_dir]. *)

external rename_native :
  Unix.file_descr -> string -> Unix.file_descr -> string -> unit
  = "caml_eio_fs_batch_rename"
(** [rename_native src a dst b] renames [a] beneath [src] to [b] beneath [dst].
*)

external link_native :
  Unix.file_descr -> string -> Unix.file_descr -> string -> unit
  = "caml_eio_fs_batch_link"
(** [link_native src a dst b] makes [b] beneath [dst] a hard link to [a] beneath
    [src]. *)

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
(** The type for a status as [fstatat] gives it, before {!stat_of_raw}. *)

external lstat_native : Unix.file_descr -> string -> raw_stat
  = "caml_eio_fs_batch_lstat"
(** [lstat_native dir name] is the status of [name] beneath [dir], never
    following a link. *)

val kind_of_mode : int -> Eio.File.Stat.kind
(** [kind_of_mode mode] is the kind of file [mode]'s type bits name. *)

val stat_of_raw : raw_stat -> Eio.File.Stat.t
(** [stat_of_raw r] is [r] as an {!Eio.File.Stat.t}. *)

val eio_unix_errors : (unit -> 'a) -> 'a
(** [eio_unix_errors fn] is [fn ()], with Unix errors converted to Eio errors.
*)

val unwrapped_dir : Eio.Fs.dir_ty Eio.Resource.t -> Eio.Fs.dir_ty Eio.Resource.t
(** [unwrapped_dir dir] is the directory beneath every {!Eio_fs.Chaos} wrapper
    of [dir], whose descriptor these calls take. *)

val held_dir : sw:Eio.Switch.t -> who:string -> _ Eio.Path.t -> Eio_unix.Fd.t
(** [held_dir ~sw ~who path] is the descriptor of the directory [path], resolved
    once through its capability and held open under [sw], the authority these
    calls take.

    @raise Invalid_argument
      naming [who] if the directory's backend has no descriptor. *)
