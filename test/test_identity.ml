(* Eio_fs.Fs.v creates an independent filesystem (eio_fs.mli). stat(2)
   identifies a file by device and inode, so two independent roots and their
   first files must not report the same identity. *)

let ( / ) = Eio.Path.( / )

let different message a b =
  let a = Eio.Path.stat ~follow:true a in
  let b = Eio.Path.stat ~follow:true b in
  Alcotest.(check bool)
    message false
    (Int64.equal a.dev b.dev && Int64.equal a.ino b.ino)

let independent_roots () =
  Eio_mock.Backend.run @@ fun () ->
  let first = Eio_fs.Fs.v () and second = Eio_fs.Fs.v () in
  different "independent filesystem roots have distinct identities" first second

let independent_files () =
  Eio_mock.Backend.run @@ fun () ->
  let first = Eio_fs.Fs.v () and second = Eio_fs.Fs.v () in
  let write fs =
    Eio.Path.save ~create:(`Exclusive 0o600) (fs / "same-name") "same bytes"
  in
  write first;
  write second;
  different "independent files with equal names and bytes stay distinct"
    (first / "same-name") (second / "same-name")

let with_fs f () = Eio_mock.Backend.run @@ fun () -> f (Eio_fs.Fs.v ())

let save fs name =
  Eio.Path.save ~create:(`Exclusive 0o600) (fs / name) "same bytes"

let aliases fs =
  save fs "file";
  Eio.Path.symlink ~link_to:"file" (fs / "alias");
  Alcotest.(check bool)
    "a file is itself" true
    (Eio_fs.Path.same_file (fs / "file") (fs / "file"));
  Alcotest.(check bool)
    "a symbolic alias has the target's identity" true
    (Eio_fs.Path.same_file (fs / "file") (fs / "alias"))

let equal_contents fs =
  save fs "left";
  save fs "right";
  Alcotest.(check bool)
    "equal bytes are distinct files" false
    (Eio_fs.Path.same_file (fs / "left") (fs / "right"))

let missing fs =
  Alcotest.(check bool)
    "an absent path is not a file, even against itself" false
    (Eio_fs.Path.same_file (fs / "absent") (fs / "absent"));
  Eio.Path.symlink ~link_to:"absent" (fs / "broken");
  Alcotest.(check bool)
    "a broken alias has no target identity" false
    (Eio_fs.Path.same_file (fs / "broken") (fs / "broken"))

let separate fs =
  let other = Eio_fs.Fs.v () in
  Alcotest.(check bool)
    "independent roots never match" false
    (Eio_fs.Path.same_file fs other)

let io_failure fs =
  save fs "file";
  let schedule =
    Eio_fs.Chaos.Schedule.scripted
      [
        {
          trigger = Op_on_path { kind = `Stat; path = "/file" };
          fault = Stat_error `Eio;
        };
      ]
  in
  let fs = Eio_fs.Chaos.wrap schedule fs in
  match Eio_fs.Path.same_file (fs / "file") (fs / "file") with
  | _ -> Alcotest.fail "an injected stat IO failure must be propagated"
  | exception Eio.Io _ -> ()

let suite =
  ( "identity",
    [
      Alcotest.test_case "independent roots" `Quick independent_roots;
      Alcotest.test_case "independent files" `Quick independent_files;
      Alcotest.test_case "file aliases" `Quick (with_fs aliases);
      Alcotest.test_case "equal contents" `Quick (with_fs equal_contents);
      Alcotest.test_case "missing files" `Quick (with_fs missing);
      Alcotest.test_case "separate roots" `Quick (with_fs separate);
      Alcotest.test_case "identity IO failures" `Quick (with_fs io_failure);
    ] )
