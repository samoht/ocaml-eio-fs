(** Filesystem calls made on the calling thread. *)

val fs : < fs : Eio.Fs.dir_ty Eio.Path.t ; .. > -> Eio.Fs.dir_ty Eio.Path.t
(** [fs env] is the unconfined root whose stat, opens, link reads and directory
    listings run on the calling thread. A link name ending in a slash keeps the
    root's resolution. A file opened to read reads on the calling thread too; a
    file opened to write and an opened directory keep the root's operations. Its
    directory barrier ({!Eio_fs_sync.Dir_sync}) is [sync] of the directory's
    descriptor, on a system thread. Errors retain their operation, path, kind
    and errno. *)
