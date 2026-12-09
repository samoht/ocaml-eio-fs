(* eio_fs_unix.mli, clone_files: each file's bytes put at its destination
   with no copy, in one hand-off. *)

open Holder

let ( / ) = Eio.Path.( / )
let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)

(* Each file at its destination, a clone or a hard link, the directories
   above made once; a destination already there is replaced; a missing
   source is an error. *)
let test_clone_files () =
  with_real_dir @@ fun dir ->
  let a = dir / "a" and b = dir / "b" in
  Eio.Path.save ~create:(`Exclusive 0o644) a "first";
  Eio.Path.save ~create:(`Exclusive 0o644) b "second";
  let one = dir / "out" / "x" / "one" and two = dir / "out" / "x" / "two" in
  Eio_fs_unix.clone_files [ (a, one); (b, two) ];
  Alcotest.(check string) "the first" "first" (Eio.Path.load one);
  Alcotest.(check string) "the second" "second" (Eio.Path.load two);
  Eio_fs_unix.clone_files [ (b, one) ];
  Alcotest.(check string) "replaced" "second" (Eio.Path.load one);
  Alcotest.(check bool)
    "a missing source" true
    (match Eio_fs_unix.clone_files [ (dir / "none", dir / "z") ] with
    | () -> false
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> true)

let suite =
  ("clone_files", [ Alcotest.test_case "each file" `Quick test_clone_files ])
