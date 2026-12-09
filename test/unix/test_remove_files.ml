(* eio_fs_unix.mli, remove_files: files unlinked in one hand-off, their
   directories synced. *)

open Holder

let ( / ) = Eio.Path.( / )
let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)

(* Each file gone, one missing skipped, the others kept. *)
let test_remove_files () =
  with_real_dir @@ fun dir ->
  Eio.Path.mkdirs ~perm:0o755 (dir / "x");
  let a = dir / "x" / "a" and b = dir / "b" and kept = dir / "kept" in
  List.iter
    (fun p -> Eio.Path.save ~create:(`Exclusive 0o644) p "bytes")
    [ a; b; kept ];
  Eio_fs_unix.remove_files [ a; b; dir / "none" ];
  let gone p = Eio.Path.kind ~follow:false p = `Not_found in
  Alcotest.(check bool) "removed" true (gone a && gone b);
  Alcotest.(check string) "the other kept" "bytes" (Eio.Path.load kept)

let suite =
  ("remove_files", [ Alcotest.test_case "each file" `Quick test_remove_files ])
