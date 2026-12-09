(* eio_fs_unix.mli, realpath: a name's symbolic links resolved beneath its
   directory capability, one component at a time, never leaving it. *)

open Holder

let ( / ) = Eio.Path.( / )
let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)

(* [dir]/cap holds real/dir/file, the capability these cases resolve beneath,
   and [dir]/secret lies beside it, outside. *)
let with_cap fn =
  with_real_dir @@ fun dir ->
  Eio.Path.mkdirs ~perm:0o700 (dir / "cap" / "real" / "dir");
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "cap/real/dir/file") "inner";
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "secret") "host";
  Eio.Switch.run @@ fun sw ->
  let cap = Eio.Path.open_dir ~sw (dir / "cap") in
  fn dir cap

let refused what path =
  match Eio_fs_unix.realpath path with
  | resolved -> Alcotest.failf "%s resolved to %a" what Eio.Path.pp resolved
  | exception Eio.Io (Eio.Fs.E (Permission_denied _), _) -> ()

(* A chain of three links, one relative to its own directory and climbing
   by "..", ends at one exact name. The capability is the caller's own,
   physically: a resolution through the unconfined root would answer the same
   string under another authority. *)
let test_chain_of_links () =
  with_cap @@ fun _dir cap ->
  Eio.Path.symlink ~link_to:"b" (cap / "a");
  Eio.Path.symlink ~link_to:"real/./dir" (cap / "b");
  Eio.Path.symlink ~link_to:"../dir" (cap / "real/dir/up");
  let path = cap / "a/up//file" in
  let resolved = Eio_fs_unix.realpath path in
  Alcotest.(check string) "canonical name" "real/dir/file" (snd resolved);
  Alcotest.(check bool) "same capability" true (fst resolved == fst path);
  Alcotest.(check string)
    "a directory" "real/dir"
    (snd (Eio_fs_unix.realpath (cap / "a/")));
  Alcotest.(check string)
    "the capability itself" ""
    (snd (Eio_fs_unix.realpath (cap / "real/dir/../..")))

(* ".." past the capability's directory is refused, written in the name or
   reached through a link, where the kernel would walk on to [secret]. *)
let test_escape_by_parent () =
  with_cap @@ fun _dir cap ->
  refused "a name climbing out" (cap / "../secret");
  refused "a name climbing out and back" (cap / "real/../../cap/real");
  Eio.Path.symlink ~link_to:"../../../secret" (cap / "real/dir/up");
  refused "a link climbing out" (cap / "real/dir/up")

(* An absolute name, or a link to one, is refused beneath a capability that
   refuses "/", as Eio.Path's own resolution is. *)
let test_escape_by_absolute_link () =
  with_cap @@ fun dir cap ->
  let secret = Eio.Path.native_exn (dir / "secret") in
  Eio.Path.symlink ~link_to:secret (cap / "abs");
  refused "an absolute link" (cap / "abs");
  refused "an absolute name" (cap / secret)

(* A cycle ends at the bound as the kernel's ELOOP does, a link to itself
   included. *)
let test_link_cycle () =
  with_cap @@ fun _dir cap ->
  Eio.Path.symlink ~link_to:"loop2" (cap / "loop1");
  Eio.Path.symlink ~link_to:"loop1" (cap / "loop2");
  Eio.Path.symlink ~link_to:"self" (cap / "self");
  List.iter
    (fun name ->
      match Eio_fs_unix.realpath (cap / name) with
      | resolved -> Alcotest.failf "%s resolved to %a" name Eio.Path.pp resolved
      | exception Eio.Io (Eio.Fs.E Symlink, _) -> ())
    [ "loop1"; "self"; "loop2/file" ]

(* The bound is 40 links, Eio's own and Linux's MAXSYMLINKS: a chain of 40
   resolves and one of 41 does not. An off-by-one either way is red. *)
let test_link_bound () =
  with_cap @@ fun _dir cap ->
  for i = 1 to 41 do
    Eio.Path.symlink ~link_to:(Fmt.str "l%d" (i - 1)) (cap / Fmt.str "l%d" i)
  done;
  Eio.Path.symlink ~link_to:"real/dir/file" (cap / "l0");
  Alcotest.(check string)
    "40 links" "real/dir/file"
    (snd (Eio_fs_unix.realpath (cap / "l39")));
  match Eio_fs_unix.realpath (cap / "l40") with
  | resolved -> Alcotest.failf "41 links resolved to %a" Eio.Path.pp resolved
  | exception Eio.Io (Eio.Fs.E Symlink, _) -> ()

(* Every component exists, and a name followed by "/" is a directory, as for
   realpath(3). *)
let test_missing_and_not_a_directory () =
  with_cap @@ fun _dir cap ->
  (match Eio_fs_unix.realpath (cap / "real/missing") with
  | resolved -> Alcotest.failf "resolved to %a" Eio.Path.pp resolved
  | exception Eio.Io (Eio.Fs.E (Not_found _), _) -> ());
  match Eio_fs_unix.realpath (cap / "real/dir/file/") with
  | resolved -> Alcotest.failf "resolved to %a" Eio.Path.pp resolved
  | exception Eio.Io _ -> ()

(* Beneath the unconfined root an absolute name, and an absolute link, resolve
   from "/". libc's realpath(3) is the independent answer: on macOS the
   temporary directory itself lies behind /var -> private/var. *)
let test_unconfined_root () =
  with_cap @@ fun dir _cap ->
  let secret = Eio.Path.native_exn (dir / "secret") in
  Eio.Path.symlink ~link_to:secret (dir / "cap" / "abs");
  Eio.Path.symlink ~link_to:"real/dir" (dir / "cap" / "rel");
  List.iter
    (fun name ->
      let path = dir / name in
      let native = Eio.Path.native_exn path in
      Alcotest.(check string)
        name (Unix.realpath native)
        (snd (Eio_fs_unix.realpath path)))
    [ "cap/abs"; "cap/rel/file"; "cap/rel/../../../secret" ]

let suite =
  ( "realpath",
    [
      Alcotest.test_case "a chain of links" `Quick test_chain_of_links;
      Alcotest.test_case "escape by .." `Quick test_escape_by_parent;
      Alcotest.test_case "escape by an absolute link" `Quick
        test_escape_by_absolute_link;
      Alcotest.test_case "a link cycle" `Quick test_link_cycle;
      Alcotest.test_case "the link bound" `Quick test_link_bound;
      Alcotest.test_case "missing, not a directory" `Quick
        test_missing_and_not_a_directory;
      Alcotest.test_case "the unconfined root" `Quick test_unconfined_root;
    ] )
