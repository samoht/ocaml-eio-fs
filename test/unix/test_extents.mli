(** The physical map of bytes not yet synced. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests that {!Eio_fs_unix.extents} places bytes written before the
    call. *)
