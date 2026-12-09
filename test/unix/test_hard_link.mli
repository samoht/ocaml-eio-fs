(** A hard link between two directory capabilities. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.link}. *)
