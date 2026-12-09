(* eio_fs_unix.mli, link: a hard link made by linkat(2) between two directory
   capabilities, each parent resolved through its own. *)

open Holder

let ( / ) = Eio.Path.( / )
let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)

(* linkat(2) between two directory capabilities, each opened on its own: the
   new name is a second name for the same inode, which (dev, ino) pins and a
   copy of the bytes would fail. *)
let test_link_between_two_capabilities () =
  with_real_dir @@ fun dir ->
  Eio.Path.mkdir ~perm:0o700 (dir / "store");
  Eio.Path.mkdir ~perm:0o700 (dir / "layout");
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "store" / "blob") "payload";
  Eio.Switch.run @@ fun sw ->
  let store = Eio.Path.open_dir ~sw (dir / "store") in
  let layout = Eio.Path.open_dir ~sw (dir / "layout") in
  Eio_fs_unix.link ~existing:(store / "blob") (layout / "blob");
  let a = Eio.Path.stat ~follow:false (dir / "store" / "blob") in
  let b = Eio.Path.stat ~follow:false (dir / "layout" / "blob") in
  Alcotest.(check (pair int64 int64))
    "one inode under two names" (a.dev, a.ino) (b.dev, b.ino);
  Alcotest.(check int64) "two links" 2L b.nlink

let test_link_refuses_an_existing_name () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "source") "new";
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "target") "old";
  (match Eio_fs_unix.link ~existing:(dir / "source") (dir / "target") with
  | () -> Alcotest.fail "link replaced a file"
  | exception Eio.Io (Eio.Fs.E (Already_exists _), _) -> ());
  Alcotest.(check string)
    "target retained" "old"
    (Eio.Path.load (dir / "target"))

(* A final symbolic link at [existing] is linked itself: following it would
   give the new name the inode of a file outside the tree the link names. *)
let test_link_never_follows_the_final_link () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "outside") "host";
  Eio.Path.symlink ~link_to:"outside" (dir / "pointer");
  Eio_fs_unix.link ~existing:(dir / "pointer") (dir / "second");
  Alcotest.(check string)
    "the new name is the link" "outside"
    (Eio.Path.read_link (dir / "second"));
  let outside = Eio.Path.stat ~follow:false (dir / "outside") in
  Alcotest.(check int64) "the target gained no name" 1L outside.nlink

(* Each parent resolves through its own capability: a name that climbs out of
   an opened subtree is refused there, before linkat(2) runs, where a native
   path would let the kernel walk out of it. *)
let test_link_stays_beneath_its_capability () =
  with_real_dir @@ fun dir ->
  Eio.Path.mkdir ~perm:0o700 (dir / "inner");
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "inner" / "file") "payload";
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "secret") "host";
  Eio.Path.with_subtree (dir / "inner") @@ fun inner ->
  (match Eio_fs_unix.link ~existing:(inner / "file") (inner / "../escaped") with
  | () -> Alcotest.fail "a link escaped its capability"
  | exception Eio.Io (Eio.Fs.E (Permission_denied _), _) -> ());
  Alcotest.(check bool)
    "nothing made outside" true
    (Eio.Path.kind ~follow:false (dir / "escaped") = `Not_found);
  (match Eio_fs_unix.link ~existing:(inner / "../secret") (inner / "taken") with
  | () -> Alcotest.fail "a link reached a file outside its capability"
  | exception Eio.Io (Eio.Fs.E (Permission_denied _), _) -> ());
  Alcotest.(check bool)
    "nothing taken inside" true
    (Eio.Path.kind ~follow:false (dir / "inner" / "taken") = `Not_found)

let suite =
  ( "hard_link",
    [
      Alcotest.test_case "between two capabilities" `Quick
        test_link_between_two_capabilities;
      Alcotest.test_case "refuses an existing name" `Quick
        test_link_refuses_an_existing_name;
      Alcotest.test_case "never follows the final link" `Quick
        test_link_never_follows_the_final_link;
      Alcotest.test_case "stays beneath its capability" `Quick
        test_link_stays_beneath_its_capability;
    ] )
