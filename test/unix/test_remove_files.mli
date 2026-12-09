(** Files unlinked in one hand-off. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.remove_files}. *)
