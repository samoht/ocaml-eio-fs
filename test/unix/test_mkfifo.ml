(* eio_fs_unix.mli, mkfifo: mkfifoat(2) on the parent a directory capability
   resolves (POSIX.1-2008, mkfifoat): a new FIFO special file, never one that
   replaces or follows an existing name. *)

open Holder

let ( / ) = Eio.Path.( / )
let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)

(* The new name is a FIFO with the permission bits asked for: a regular file
   made in its place, or the mode left at the default, fails here. The umask
   of a test process does not clear owner bits. *)
let test_mkfifo_makes_a_fifo () =
  with_real_dir @@ fun dir ->
  Eio_fs_unix.mkfifo ~perm:0o600 (dir / "pipe");
  let st = Eio.Path.stat ~follow:false (dir / "pipe") in
  Alcotest.(check bool) "a FIFO" true (st.kind = `Fifo);
  Alcotest.(check int) "its permission bits" 0o600 (st.perm land 0o700)

(* An existing name, a dangling symbolic link included, is refused and kept:
   replacing it would lose a file, and following the link would make the
   FIFO at its target. *)
let test_mkfifo_refuses_an_existing_name () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "file") "kept";
  (match Eio_fs_unix.mkfifo ~perm:0o600 (dir / "file") with
  | () -> Alcotest.fail "mkfifo replaced a file"
  | exception Eio.Io (Eio.Fs.E (Already_exists _), _) -> ());
  Alcotest.(check string) "file kept" "kept" (Eio.Path.load (dir / "file"));
  Eio.Path.symlink ~link_to:"target" (dir / "pointer");
  (match Eio_fs_unix.mkfifo ~perm:0o600 (dir / "pointer") with
  | () -> Alcotest.fail "mkfifo followed or replaced a link"
  | exception Eio.Io (Eio.Fs.E (Already_exists _), _) -> ());
  Alcotest.(check bool)
    "nothing made at the target" true
    (Eio.Path.kind ~follow:false (dir / "target") = `Not_found)

(* The parent resolves through the capability: a name that climbs out of an
   opened subtree is refused before mkfifoat(2) runs. *)
let test_mkfifo_stays_beneath_its_capability () =
  with_real_dir @@ fun dir ->
  Eio.Path.mkdir ~perm:0o700 (dir / "inner");
  Eio.Path.with_subtree (dir / "inner") @@ fun inner ->
  (match Eio_fs_unix.mkfifo ~perm:0o600 (inner / "../escaped") with
  | () -> Alcotest.fail "mkfifo escaped its capability"
  | exception Eio.Io (Eio.Fs.E (Permission_denied _), _) -> ());
  Alcotest.(check bool)
    "nothing made outside" true
    (Eio.Path.kind ~follow:false (dir / "escaped") = `Not_found)

(* The FIFO opens at both ends through Eio.Path, each end in its own fiber of
   one domain, and carries a byte. The read end's open returns at once
   (eio_posix opens O_NONBLOCK) or waits for the writer off the domain
   (eio_linux, in io_uring's workers): an open(2) that blocked the domain for
   the other end would hang here, and a reader that took the FIFO without a
   writer for end of file would read nothing. *)
let test_mkfifo_carries_a_byte_through_eio () =
  with_real_dir @@ fun dir ->
  Eio_fs_unix.mkfifo ~perm:0o600 (dir / "pipe");
  Eio.Switch.run @@ fun sw ->
  let buf = Cstruct.create 1 in
  Eio.Fiber.both
    (fun () -> Eio.Flow.read_exact (Eio.Path.open_in ~sw (dir / "pipe")) buf)
    (fun () ->
      Eio.Fiber.yield ();
      Eio.Flow.copy_string "x"
        (Eio.Path.open_out ~sw ~create:`Never (dir / "pipe")));
  Alcotest.(check string) "the byte written" "x" (Cstruct.to_string buf)

let suite =
  ( "mkfifo",
    [
      Alcotest.test_case "makes a FIFO" `Quick test_mkfifo_makes_a_fifo;
      Alcotest.test_case "carries a byte through Eio" `Quick
        test_mkfifo_carries_a_byte_through_eio;
      Alcotest.test_case "refuses an existing name" `Quick
        test_mkfifo_refuses_an_existing_name;
      Alcotest.test_case "stays beneath its capability" `Quick
        test_mkfifo_stays_beneath_its_capability;
    ] )
