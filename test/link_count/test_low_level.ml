let ( / ) = Eio.Path.( / )

let with_fs f =
  Eio_mock.Backend.run @@ fun () ->
  let fs = Eio_fs.Fs.v () in
  Fun.protect ~finally:(fun () -> Eio.Resource.close (fst fs)) (fun () -> f fs)

let save fs name bytes =
  Eio.Path.save ~create:(`Exclusive 0o600) (fs / name) bytes

let named fs name = (Eio.Path.stat ~follow:false (fs / name)).nlink
let links file = (Eio.File.stat file).nlink

(* POSIX.1-2024 stat, unlink and rename: st_nlink counts directory links;
   removing the last name keeps an open file description alive. Exact content
   catches truncation or rebinding the descriptor to the replacement inode. *)
let test_created () =
  with_fs @@ fun fs ->
  save fs "one" "original";
  Alcotest.(check int64)
    "a named regular file has exactly one link" 1L (named fs "one");
  match
    Eio_fs.Nofollow.with_regular (fs / "one") (fun _ stat -> stat.nlink)
  with
  | Ok count -> Alcotest.(check int64) "the ordinary guard accepts it" 1L count
  | Error why -> Alcotest.fail why

let test_unlinked () =
  with_fs @@ fun fs ->
  save fs "one" "original";
  Eio.Switch.run @@ fun sw ->
  let fd = Eio.Path.open_in ~sw (fs / "one") in
  Eio.Path.unlink (fs / "one");
  Alcotest.(check int64) "the last name is gone" 0L (links fd);
  Alcotest.(check bool)
    "no stale name remains" true
    (Eio.Path.kind ~follow:false (fs / "one") = `Not_found);
  let bytes = Cstruct.create 8 in
  Eio.Flow.read_exact fd bytes;
  Alcotest.(check string)
    "the open snapshot survives removal" "original" (Cstruct.to_string bytes)

let test_replaced () =
  with_fs @@ fun fs ->
  save fs "old" "original";
  save fs "new" "replaced";
  Eio.Switch.run @@ fun sw ->
  let old = Eio.Path.open_in ~sw (fs / "old") in
  let replacement = Eio.Path.open_in ~sw (fs / "new") in
  Eio.Path.rename (fs / "new") (fs / "old");
  Alcotest.(check int64) "the replaced descriptor has no name" 0L (links old);
  Alcotest.(check int64)
    "the moved descriptor keeps its one name" 1L (links replacement);
  Alcotest.(check int64) "the destination names one file" 1L (named fs "old");
  let bytes = Cstruct.create 8 in
  Eio.Flow.read_exact old bytes;
  Alcotest.(check string)
    "replacement never truncates the opened old snapshot" "original"
    (Cstruct.to_string bytes);
  Alcotest.(check string)
    "the destination is the replacement's exact bytes" "replaced"
    (Eio.Path.load (fs / "old"))

let test_renamed () =
  with_fs @@ fun fs ->
  save fs "one" "original";
  Eio.Path.mkdirs ~perm:0o700 (fs / "dir");
  Eio.Switch.run @@ fun sw ->
  let fd = Eio.Path.open_in ~sw (fs / "one") in
  Eio.Path.rename (fs / "one") (fs / "dir/two");
  Eio.Path.rename (fs / "dir/two") (fs / "dir/two");
  Alcotest.(check int64)
    "a move and a self-rename preserve one name" 1L (links fd);
  Alcotest.(check int64)
    "the moved path agrees with its descriptor" 1L (named fs "dir/two");
  Alcotest.(check string)
    "rename keeps exact content" "original"
    (Eio.Path.load (fs / "dir/two"))

let suite =
  ( "low_level",
    [
      Alcotest.test_case "a created file has one link" `Quick test_created;
      Alcotest.test_case "unlink retains an unnamed open snapshot" `Quick
        test_unlinked;
      Alcotest.test_case "replacement detaches only the old snapshot" `Quick
        test_replaced;
      Alcotest.test_case "moves preserve the file's link" `Quick test_renamed;
    ] )
