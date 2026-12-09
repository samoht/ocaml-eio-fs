(* eio_fs_unix.mli, set_times: utimensat(2) on the parent a directory
   capability resolves, with AT_SYMLINK_NOFOLLOW (POSIX.1-2008, utimensat):
   a time given is set, UTIME_NOW is the current time, and UTIME_OMIT leaves
   the time as it was. *)

open Holder

let ( / ) = Eio.Path.( / )
let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)

(* A quarter second is exact in binary, so the nanoseconds utimensat(2) takes
   come back as the same float: a conversion that drops the fraction, or
   rounds it to a microsecond the way utimes(2) does not, is caught here. *)
let stamp = 1_000_000_000.25

let times path =
  let st = Eio.Path.stat ~follow:false path in
  (st.atime, st.mtime)

let test_set_times_sets_both () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "f") "payload";
  Eio_fs_unix.set_times ~atime:(`At stamp) ~mtime:(`At (stamp +. 1.)) (dir / "f");
  Alcotest.(check (pair (float 0.) (float 0.)))
    "atime and mtime, each its own"
    (stamp, stamp +. 1.)
    (times (dir / "f"))

(* An absent time is UTIME_OMIT: an implementation that sets it to the other
   time, or to the current one, moves the atime this asserts. *)
let test_set_times_leaves_an_absent_time () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "f") "payload";
  Eio_fs_unix.set_times ~atime:(`At stamp) ~mtime:(`At stamp) (dir / "f");
  Eio_fs_unix.set_times ~mtime:(`At (stamp +. 7.)) (dir / "f");
  Alcotest.(check (pair (float 0.) (float 0.)))
    "atime kept"
    (stamp, stamp +. 7.)
    (times (dir / "f"));
  Eio_fs_unix.set_times ~atime:(`At (stamp +. 3.)) (dir / "f");
  Alcotest.(check (pair (float 0.) (float 0.)))
    "mtime kept"
    (stamp +. 3., stamp +. 7.)
    (times (dir / "f"))

(* UTIME_NOW is the kernel's current time, which a filesystem may store to
   the second and a coarse kernel clock may read a little behind the wall
   clock: the bound is the whole second before the call. *)
let test_set_times_now () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "f") "payload";
  Eio_fs_unix.set_times ~atime:(`At stamp) ~mtime:(`At stamp) (dir / "f");
  let before = Float.of_int (truncate (Unix.gettimeofday ())) in
  Eio_fs_unix.set_times ~mtime:`Now (dir / "f");
  let atime, mtime = times (dir / "f") in
  Alcotest.(check (float 0.)) "atime kept" stamp atime;
  Alcotest.(check bool) "mtime is the current time" true (mtime >= before)

(* A final symbolic link has its own times set: following it would let a
   link in the tree reach a file outside it. *)
let test_set_times_never_follows_the_final_link () =
  with_real_dir @@ fun dir ->
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "target") "host";
  Eio_fs_unix.set_times ~atime:(`At stamp) ~mtime:(`At stamp) (dir / "target");
  Eio.Path.symlink ~link_to:"target" (dir / "pointer");
  Eio_fs_unix.set_times
    ~atime:(`At (stamp +. 5.))
    ~mtime:(`At (stamp +. 5.))
    (dir / "pointer");
  Alcotest.(check (pair (float 0.) (float 0.)))
    "the link's own times"
    (stamp +. 5., stamp +. 5.)
    (times (dir / "pointer"));
  Alcotest.(check (pair (float 0.) (float 0.)))
    "the target untouched" (stamp, stamp)
    (times (dir / "target"))

(* The parent resolves through the capability: a name that climbs out of an
   opened subtree is refused before utimensat(2) runs, where a native path
   would let the kernel walk out of it. *)
let test_set_times_stays_beneath_its_capability () =
  with_real_dir @@ fun dir ->
  Eio.Path.mkdir ~perm:0o700 (dir / "inner");
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "secret") "host";
  Eio_fs_unix.set_times ~atime:(`At stamp) ~mtime:(`At stamp) (dir / "secret");
  Eio.Path.with_subtree (dir / "inner") @@ fun inner ->
  (match
     Eio_fs_unix.set_times ~mtime:(`At (stamp +. 9.)) (inner / "../secret")
   with
  | () -> Alcotest.fail "set_times reached a file outside its capability"
  | exception Eio.Io (Eio.Fs.E (Permission_denied _), _) -> ());
  Alcotest.(check (pair (float 0.) (float 0.)))
    "the file outside untouched" (stamp, stamp)
    (times (dir / "secret"))

let test_set_times_missing () =
  with_real_dir @@ fun dir ->
  match Eio_fs_unix.set_times ~mtime:(`At stamp) (dir / "absent") with
  | () -> Alcotest.fail "set_times made or found a missing file"
  | exception Eio.Io (Eio.Fs.E (Not_found _), _) -> ()

let suite =
  ( "set_times",
    [
      Alcotest.test_case "sets both" `Quick test_set_times_sets_both;
      Alcotest.test_case "leaves an absent time" `Quick
        test_set_times_leaves_an_absent_time;
      Alcotest.test_case "now" `Quick test_set_times_now;
      Alcotest.test_case "never follows the final link" `Quick
        test_set_times_never_follows_the_final_link;
      Alcotest.test_case "stays beneath its capability" `Quick
        test_set_times_stays_beneath_its_capability;
      Alcotest.test_case "missing" `Quick test_set_times_missing;
    ] )
