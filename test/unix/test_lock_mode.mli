(** The lock's shared and exclusive modes, and the file a hold names. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests [mode] on {!Eio_fs_unix.with_lock} and
    {!Eio_fs_unix.Held.take}, and {!Eio_fs_unix.Held.id}. *)
