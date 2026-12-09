(** Access and modification times set beneath a directory capability. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.set_times}. *)
