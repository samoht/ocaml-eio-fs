(** Directory names and the file descriptors they keep alive. *)

val suite : string * unit Alcotest.test_case list
(** [suite] checks regular-file link metadata and retained snapshots. *)
