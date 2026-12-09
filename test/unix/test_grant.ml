(* eio_fs_unix.mli, grant_owners and granting: the owner's write bits given
   back to each named tree, and a refused call asked once more after them. *)

open Holder

let ( / ) = Eio.Path.( / )
let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)
let perm p = (Eio.Path.stat ~follow:false p).perm

(* Each named tree is granted to its owner, and a tree beside them that no
   name reaches is left as it is. *)
let test_grant_owners () =
  with_real_dir @@ fun dir ->
  List.iter
    (fun d -> Eio.Path.mkdirs ~perm:0o755 (dir / d))
    [ "a/sub"; "b/c/sub"; "left/sub" ];
  let locked = [ dir / "a"; dir / "a" / "sub"; dir / "b" / "c" / "sub" ] in
  let left = dir / "left" in
  List.iter
    (fun p -> Eio.Path.chmod ~follow:false ~perm:0o555 p)
    (left :: locked);
  Eio_fs_unix.grant_owners dir [ "a"; "b/c" ];
  Alcotest.(check (list int))
    "each tree named, a name of two segments among them, is the owner's"
    [ 0o755; 0o755; 0o755 ] (List.map perm locked);
  (* A grant of the whole directory would open [left] too. *)
  Alcotest.(check int) "a tree no name reaches is left" 0o555 (perm left);
  Eio_fs_unix.grant_owner left

(* A first answer that succeeds is the answer, the tree unwalked; one that
   fails is asked once more, after the tree is granted to its owner. *)
let test_granting () =
  with_real_dir @@ fun dir ->
  let tree = dir / "tree" in
  Eio.Path.mkdirs ~perm:0o755 (tree / "sub");
  Eio.Path.chmod ~follow:false ~perm:0o555 (tree / "sub");
  let asked = ref [] in
  let answer =
    Eio_fs_unix.granting tree (fun () ->
        asked := perm (tree / "sub") :: !asked;
        Ok ())
  in
  Alcotest.(check (result unit string)) "the first answer" (Ok ()) answer;
  Alcotest.(check (list int)) "asked once, ungranted" [ 0o555 ] !asked;
  asked := [];
  let answer =
    Eio_fs_unix.granting tree (fun () ->
        asked := perm (tree / "sub") :: !asked;
        match !asked with [ _ ] -> Error "refused" | _ -> Ok ())
  in
  Alcotest.(check (result unit string)) "the second answer" (Ok ()) answer;
  Alcotest.(check (list int))
    "asked again once the tree is the owner's" [ 0o755; 0o555 ] !asked;
  let calls = ref 0 in
  let answer =
    Eio_fs_unix.granting tree (fun () ->
        incr calls;
        Error "refused")
  in
  Alcotest.(check (result unit string))
    "a second refusal is the answer" (Error "refused") answer;
  Alcotest.(check int) "asked twice, no more" 2 !calls

let suite =
  ( "grant",
    [
      Alcotest.test_case "grant_owners: each named tree" `Quick
        test_grant_owners;
      Alcotest.test_case "granting: once more, granted" `Quick test_granting;
    ] )
