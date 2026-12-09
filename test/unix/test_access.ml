(* eio_fs_unix.mli, access: faccessat(2) with AT_EACCESS on the parent a
   directory capability resolves (POSIX.1-2008, faccessat): the permission
   the effective user holds, a final symbolic link followed through the
   capability and never by the kernel. *)

open Holder

let ( / ) = Eio.Path.( / )
let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)
let file dir name perm = Eio.Path.save ~create:(`Exclusive perm) (dir / name) ""
let root = Unix.geteuid () = 0

(* The executable bit is the one of the class the effective user falls in:
   owner here. A check that answers "any execute bit set" says yes to the
   group-and-other-only file; one that ignores the bits says yes to all. *)
let test_access_answers_the_effective_user () =
  with_real_dir @@ fun dir ->
  file dir "tool" 0o700;
  file dir "data" 0o600;
  file dir "theirs" 0o055;
  let access modes name = Eio_fs_unix.access modes (dir / name) in
  Alcotest.(check bool) "owner executes" true (access [ `Execute ] "tool");
  Alcotest.(check bool)
    "owner reads and executes" true
    (access [ `Read; `Execute ] "tool");
  Alcotest.(check bool) "no execute bit" false (access [ `Execute ] "data");
  Alcotest.(check bool) "owner writes" true (access [ `Write ] "data");
  Alcotest.(check bool)
    "group and other bits are not the owner's" root
    (access [ `Execute ] "theirs");
  Alcotest.(check bool) "an empty list asks existence" true (access [] "data")

(* A final symbolic link is answered for its target: one answered for the
   link itself, whose own bits grant everything, says yes to all three. *)
let test_access_follows_a_link_through_its_capability () =
  with_real_dir @@ fun dir ->
  file dir "tool" 0o700;
  file dir "data" 0o600;
  Eio.Path.symlink ~link_to:"tool" (dir / "to-tool");
  Eio.Path.symlink ~link_to:"to-tool" (dir / "to-to-tool");
  Eio.Path.symlink ~link_to:"data" (dir / "to-data");
  Eio.Path.symlink ~link_to:"absent" (dir / "dangling");
  let access name = Eio_fs_unix.access [ `Execute ] (dir / name) in
  Alcotest.(check bool) "an executable target" true (access "to-tool");
  Alcotest.(check bool) "a chain of links" true (access "to-to-tool");
  Alcotest.(check bool) "a target with no execute bit" false (access "to-data");
  Alcotest.(check bool) "a dangling link" false (access "dangling")

(* A file access(2) cannot reach answers false, as access(2) does: a missing
   name, a missing parent and a parent that is no directory. *)
let test_access_is_false_for_a_missing_file () =
  with_real_dir @@ fun dir ->
  file dir "tool" 0o700;
  let access path = Eio_fs_unix.access [ `Execute ] (dir / path) in
  Alcotest.(check bool) "a missing name" false (access "absent");
  Alcotest.(check bool) "a missing parent" false (access "absent/tool");
  Alcotest.(check bool) "a parent that is a file" false (access "tool/tool")

let refused what fn =
  match fn () with
  | answer -> Alcotest.failf "%s answered %b instead of a refusal" what answer
  | exception Eio.Io (Eio.Fs.E (Permission_denied _), _) -> ()

(* A name that climbs out of an opened subtree, or a link beneath it whose
   target does, is refused: answering false for it, as for a missing file,
   would hide the escape. *)
let test_access_refuses_a_name_out_of_its_capability () =
  with_real_dir @@ fun dir ->
  file dir "escaped" 0o700;
  Eio.Path.mkdir ~perm:0o700 (dir / "inner");
  Eio.Path.symlink ~link_to:"../escaped" (dir / "inner" / "up");
  Eio.Path.symlink
    ~link_to:(Eio.Path.native_exn (dir / "escaped"))
    (dir / "inner" / "absolute");
  Eio.Path.with_subtree (dir / "inner") @@ fun inner ->
  let access name () = Eio_fs_unix.access [ `Execute ] (inner / name) in
  refused "a dot-dot name" (access "../escaped");
  refused "a link climbing out" (access "up");
  refused "an absolute link" (access "absolute")

let suite =
  ( "access",
    [
      Alcotest.test_case "answers the effective user" `Quick
        test_access_answers_the_effective_user;
      Alcotest.test_case "follows a link through its capability" `Quick
        test_access_follows_a_link_through_its_capability;
      Alcotest.test_case "is false for a missing file" `Quick
        test_access_is_false_for_a_missing_file;
      Alcotest.test_case "refuses a name out of its capability" `Quick
        test_access_refuses_a_name_out_of_its_capability;
    ] )
