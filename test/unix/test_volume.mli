(** The volume's used space. *)

val suite : string * unit Alcotest.test_case list
(** [suite] tests {!Eio_fs_unix.volume_used} and {!Eio_fs_unix.space} against
    {!Eio_fs_unix.statvfs}, and {!Eio_fs_unix.statvfs}'s sizes against
    [stat -f]. *)
