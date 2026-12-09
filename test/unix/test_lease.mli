(** Tests for leases: what a wait on, or a look at, a lease another process
    holds keeps open, what a shared lease holds and refuses, and what an
    inherited descriptor keeps. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.Lease}'s waits, looks and readers. *)
