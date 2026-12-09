(* eio_fs_unix.mli, publish_files: written files made durable and moved
   into place together. *)

open Holder

let ( / ) = Eio.Path.( / )
let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)

(* Each file at its destination, the directories above made, one there
   already replaced, the temporaries gone; a missing one is an error. *)
let test_publish_files () =
  with_real_dir @@ fun dir ->
  let a = dir / "a.tmp" and b = dir / "b.tmp" in
  Eio.Path.save ~create:(`Exclusive 0o644) a "first";
  Eio.Path.save ~create:(`Exclusive 0o644) b "second";
  let one = dir / "out" / "one" and two = dir / "two" in
  Eio.Path.save ~create:(`Exclusive 0o644) two "old";
  Eio_fs_unix.publish_files [ (a, one); (b, two) ];
  Alcotest.(check string) "the first" "first" (Eio.Path.load one);
  Alcotest.(check string) "the second, replaced" "second" (Eio.Path.load two);
  Alcotest.(check bool)
    "the temporaries moved" true
    (Eio.Path.kind ~follow:false a = `Not_found
    && Eio.Path.kind ~follow:false b = `Not_found);
  Alcotest.(check bool)
    "a missing one" true
    (match Eio_fs_unix.publish_files [ (dir / "none", dir / "z") ] with
    | () -> false
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> true)

let suite =
  ("publish_files", [ Alcotest.test_case "each file" `Quick test_publish_files ])
