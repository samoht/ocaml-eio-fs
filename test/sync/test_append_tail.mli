(** Journal append commit-boundary tests. *)

val suite : unit Alcotest.test
(** [suite] checks exact committed-prefix recovery in memory and on POSIX. *)
