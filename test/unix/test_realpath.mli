(** A name's symbolic links resolved beneath its directory capability. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.realpath}. *)
