(** The grant of a tree to its owner, by name and around a refused call. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.grant_owners} and {!Eio_fs_unix.granting}. *)
