(** The system's reason for a failed file operation. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.unix_error} and {!Eio_fs_unix.error_message}. *)
