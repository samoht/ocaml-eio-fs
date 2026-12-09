(** Permission probes as the effective user beneath a directory capability. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.access}. *)
