(** FIFO special files made beneath a directory capability. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.mkfifo}. *)
