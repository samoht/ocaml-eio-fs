(* workers.md, Durable admission: LF commits a journal record. An
   unterminated tail has no authority and is discarded under the writer lock. *)
let ( / ) = Eio.Path.( / )

let cases =
  [
    ("", "new\n");
    ("pending\n", "pending\nnew\n");
    ("pending\nfinished", "pending\nnew\n");
    ("finished", "new\n");
    ("bad committed JSON\npartial", "bad committed JSON\nnew\n");
    ("pending\n" ^ String.make 9000 'x', "pending\nnew\n");
  ]

let exercise p =
  List.iter
    (fun (before, expected) ->
      Eio.Path.save ~create:(`Or_truncate 0o600) p before;
      Eio_fs_sync.append_lines ~tail:`Discard p [ "new" ];
      Alcotest.(check string)
        "LF boundary: catches promoting a torn record by adding its LF" expected
        (Eio.Path.load p))
    cases;
  Eio.Path.save ~create:(`Or_truncate 0o600) p "pending\ntorn";
  Eio_fs_sync.append_lines ~tail:`Discard p [];
  Alcotest.(check string)
    "empty append still recovers committed prefix" "pending\n" (Eio.Path.load p);
  Eio.Path.unlink p;
  Eio_fs_sync.append_lines ~tail:`Discard p [];
  Alcotest.(check bool)
    "empty append creates nothing" true
    (Eio.Path.kind ~follow:true p = `Not_found)

let test_memory () =
  Eio_mock.Backend.run @@ fun () ->
  Eio_fs.run @@ fun env -> exercise (env#fs / "journal")

let test_posix () =
  Eio_main.run @@ fun env ->
  let p = Eio.Stdenv.cwd env / "append-tail-journal" in
  Eio.Path.save ~create:(`Exclusive 0o600) p "";
  Fun.protect
    ~finally:(fun () -> Eio.Path.unlink ~missing_ok:true p)
    (fun () -> exercise p)

let suite =
  ( "append_tail",
    [
      Alcotest.test_case "memory" `Quick test_memory;
      Alcotest.test_case "posix" `Quick test_posix;
    ] )
