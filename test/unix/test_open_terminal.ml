(* eio_fs_unix.mli, open_terminal: openat(2) with O_NOCTTY (POSIX.1-2008,
   open: "If set and path identifies a terminal device, open() shall not cause
   the terminal device to become the controlling terminal for the process") on
   the parent a directory capability resolves, a final symbolic link followed
   beneath that capability. *)

open Holder

let ( / ) = Eio.Path.( / )

(* What [path] carries to the pseudoterminal device of [pty] when opened as a
   terminal: the byte written, so the open reached the terminal device and
   answers a flow on it. *)
let carried ~sw pty path =
  let file = Eio_fs_unix.open_terminal ~sw path in
  Eio.Flow.copy_string "x" file;
  let buf = Cstruct.create 1 in
  Eio.Flow.read_exact (Eio_unix.Pty.source pty) buf;
  Cstruct.to_string buf

let test_carries_a_byte () =
  with_real_dir_env @@ fun env _dir ->
  Eio.Switch.run @@ fun sw ->
  let pty = Eio_unix.Pty.open_pty ~sw () in
  let path = Eio.Path.(Eio.Stdenv.fs env / Eio_unix.Pty.name pty) in
  Alcotest.(check string) "the byte written" "x" (carried ~sw pty path)

(* A session leader with no controlling terminal keeps none after the open:
   an open without O_NOCTTY makes the terminal its controlling terminal on
   Linux, and the child exits 1. BSD and Darwin never assign one at open. *)
let test_leaves_no_controlling_terminal () =
  with_real_dir_env @@ fun env _dir ->
  Eio.Switch.run @@ fun sw ->
  let pty = Eio_unix.Pty.open_pty ~sw () in
  let self = Sys.executable_name in
  let child =
    Eio.Process.spawn ~sw
      (Eio.Stdenv.process_mgr env)
      ~executable:self
      [ self; Holder.no_ctty_arg; Eio_unix.Pty.name pty ]
  in
  Alcotest.check status "no controlling terminal" (`Exited 0)
    (Eio.Process.await child)

(* The device [file] is open on, by identity: a regular file in its place, or
   another device, fails here. *)
let check_same_device what expected file =
  let st = Eio.File.stat file in
  Alcotest.(check bool)
    (what ^ ": a character device")
    true
    (st.kind = `Character_special);
  Alcotest.(check (pair int64 int64))
    (what ^ ": the device's identity")
    (expected.Eio.File.Stat.dev, expected.ino)
    (st.dev, st.ino)

(* A final symbolic link is followed through the capability, to its target
   resolved again from the link's parent: from a directory of the whole file
   system to /dev/null, and refused from an opened subtree, which the absolute
   target leaves. A link to itself is refused once the bound on links is
   reached, rather than followed forever. *)
let test_follows_a_link_beneath_its_capability () =
  with_real_dir_env @@ fun env dir ->
  Eio.Switch.run @@ fun sw ->
  let null = Eio.Path.(Eio.Stdenv.fs env / "/dev/null") in
  let expected = Eio.Path.stat ~follow:true null in
  Eio.Path.mkdir ~perm:0o700 (dir / "inner");
  Eio.Path.symlink ~link_to:"/dev/null" (dir / "inner" / "null");
  Eio.Path.symlink ~link_to:"null" (dir / "inner" / "relative");
  check_same_device "through the link" expected
    (Eio_fs_unix.open_terminal ~sw (dir / "inner" / "null"));
  check_same_device "through two links" expected
    (Eio_fs_unix.open_terminal ~sw (dir / "inner" / "relative"));
  Eio.Path.symlink ~link_to:"loop" (dir / "inner" / "loop");
  (match Eio_fs_unix.open_terminal ~sw (dir / "inner" / "loop") with
  | _ -> Alcotest.fail "open_terminal opened a link to itself"
  | exception Eio.Io (Eio.Fs.E Symlink, _) -> ());
  Eio.Path.with_subtree (dir / "inner") @@ fun inner ->
  match Eio_fs_unix.open_terminal ~sw (inner / "relative") with
  | _ -> Alcotest.fail "open_terminal followed a link out of its capability"
  | exception Eio.Io (Eio.Fs.E (Permission_denied _), _) -> ()

(* The parent resolves through the capability: a name that climbs out of an
   opened subtree is refused before openat(2) runs. *)
let test_stays_beneath_its_capability () =
  with_real_dir_env @@ fun _env dir ->
  Eio.Switch.run @@ fun sw ->
  Eio.Path.mkdir ~perm:0o700 (dir / "inner");
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "outside") "";
  Eio.Path.with_subtree (dir / "inner") @@ fun inner ->
  match Eio_fs_unix.open_terminal ~sw (inner / "../outside") with
  | _ -> Alcotest.fail "open_terminal escaped its capability"
  | exception Eio.Io (Eio.Fs.E (Permission_denied _), _) -> ()

let suite =
  ( "open_terminal",
    [
      Alcotest.test_case "carries a byte" `Quick test_carries_a_byte;
      Alcotest.test_case "leaves no controlling terminal" `Quick
        test_leaves_no_controlling_terminal;
      Alcotest.test_case "follows a link beneath its capability" `Quick
        test_follows_a_link_beneath_its_capability;
      Alcotest.test_case "stays beneath its capability" `Quick
        test_stays_beneath_its_capability;
    ] )
