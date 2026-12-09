(** Filesystem identity across independent in-memory roots. *)
val suite : unit Alcotest.test
(** [suite] pins exact device/inode identity separation. *)
