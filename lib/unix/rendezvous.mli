(** A critical section over a lock file, for a component that takes one as an
    {!Eio_fs_sync.Lock.t}. *)

val section :
  ?block:[ `Yes | `No | `Fibers | `For of float ] ->
  ?create:[ `Never | `If_missing of Eio.File.Unix_perm.t ] ->
  ?contents:string ->
  _ Eio.Path.t ->
  Eio_fs_sync.Lock.t
(** [section path] is {!Eio_fs_unix.lock_section}[ path]. *)
