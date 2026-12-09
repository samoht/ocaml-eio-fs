(* eio_fs_unix.mli, extents: bytes written and not yet synced are a file's
   bytes as much as synced ones. ext4 holds them under delayed allocation, with
   no block chosen, until writeback, and APFS places part of them, so a map
   asked of them answered EOPNOTSUPP on one and stopped short on the other. *)
let test_extents_place_unsynced_bytes () =
  Holder.with_real_dir_env @@ fun _env dir ->
  let path = Eio.Path.(native_exn (dir / "unsynced.bin")) in
  let fd = Unix.openfile path [ Unix.O_RDWR; Unix.O_CREAT ] 0o600 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  let block = Bytes.make 65536 'x' in
  let n = Unix.write fd block 0 (Bytes.length block) in
  Alcotest.(check int) "the whole block was written" (Bytes.length block) n;
  let es = Eio_fs_unix.extents fd ~offset:0L ~length:65536L ~max:16 in
  Alcotest.(check int64)
    "the extents cover every byte written" 65536L
    (List.fold_left
       (fun acc (e : Eio_fs_unix.extent) -> Int64.add acc e.length)
       0L es);
  List.iter
    (fun (e : Eio_fs_unix.extent) ->
      Alcotest.(check bool)
        "every extent has a device address" true
        (Int64.compare e.physical 0L >= 0))
    es

let suite =
  ( "extents",
    [
      Alcotest.test_case "extents place unsynced bytes" `Quick
        test_extents_place_unsynced_bytes;
    ] )
