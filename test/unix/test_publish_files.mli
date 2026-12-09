(** Written files made durable and moved into place together. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.publish_files}. *)
