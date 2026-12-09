(** Files put in place with no copy, in one hand-off. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.clone_files}. *)
