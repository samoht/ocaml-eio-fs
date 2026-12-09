(** Filesystem calls made on the calling thread. *)

val fs : < fs : Eio.Fs.dir_ty Eio.Path.t ; .. > -> Eio.Fs.dir_ty Eio.Path.t
(** [fs env] is the unconfined root whose stat, opens, link reads and directory
    listings run on the calling thread. A link name ending in a slash keeps the
    root's resolution. Opened files and directories keep the root's other
    operations. Errors retain their operation, path, kind and errno. *)
