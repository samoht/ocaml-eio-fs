(* The lock's two modes and the identity of the file a hold has.

   A [`Shared] hold keeps out exclusive holders only: two readers of one file
   are granted together, and a writer over either is refused. Between
   processes that is the POSIX record lock's read lock (POSIX.1-2017 fcntl,
   F_RDLCK: "any number of processes may hold a read lock on a segment"). In
   this process the record lock is the process's, not the holder's: the same
   section says "all locks associated with a file for a given process shall be
   removed when a file descriptor for that file is closed by that process", and
   an unlock through any descriptor drops it for all. So the readers of one
   file in this process share one operating-system lock, which only the last of
   them lets go, and no descriptor on the file is closed while any of them
   holds it. *)

open Holder

let ( / ) = Eio.Path.( / )
let with_real_dir fn = with_real_dir_env (fun _env dir -> fn dir)

(* Whether another process is granted the record lock over [lock] in [mode]
   ([--try-eio-fs-lock], [--try-eio-fs-read-lock] in [test.ml]). *)
let another_process_is_granted ~env ?(mode = `Exclusive) lock =
  let self = Sys.executable_name in
  let arg =
    match mode with
    | `Exclusive -> "--try-eio-fs-lock"
    | `Shared -> "--try-eio-fs-read-lock"
  in
  Eio.Switch.run @@ fun sw ->
  let child =
    Eio.Process.spawn ~sw
      (Eio.Stdenv.process_mgr env)
      ~executable:self
      [ self; arg; Eio.Path.native_exn lock ]
  in
  match Eio.Process.await child with
  | `Exited 0 -> true
  | `Exited 3 -> false
  | `Exited n -> Alcotest.failf "lock asker exited %d" n
  | `Signaled n -> Alcotest.failf "lock asker took signal %d" n

let refused_to ~holder what fn =
  match fn () with
  | _ -> Alcotest.failf "%s was granted" what
  | exception Eio_fs_unix.Lock_unavailable refused ->
      Alcotest.(check (option int))
        (what ^ ": the holder") holder refused.holder

let this_process () = Some (Unix.getpid ())

(* Two readers are granted together, in this process and beside another
   process's reader; a writer over them is refused, here and elsewhere. *)
let test_two_shared_holders_are_granted () =
  with_real_dir_env @@ fun env dir ->
  let lock = dir / "lock" in
  Eio.Switch.run @@ fun sw ->
  let _first = Eio_fs_unix.Held.take ~sw ~mode:`Shared ~block:`No lock in
  let _second = Eio_fs_unix.Held.take ~sw ~mode:`Shared ~block:`No lock in
  refused_to ~holder:(this_process ()) "an exclusive lock over two readers"
    (fun () -> Eio_fs_unix.with_lock ~block:`No lock ignore);
  if not (another_process_is_granted ~env ~mode:`Shared lock) then
    Alcotest.fail "another process's reader was refused beside two readers";
  if another_process_is_granted ~env lock then
    Alcotest.fail "another process's writer was granted over two readers"

(* A reader's release while another reader holds keeps the lock: an unlock or
   a close of the first reader's descriptor would drop the process's lock
   under the second, and another process's writer would be granted. The last
   reader's release lets it go; releasing again does nothing. *)
let test_the_last_reader_lets_the_lock_go () =
  with_real_dir_env @@ fun env dir ->
  let lock = dir / "lock" in
  Eio.Switch.run @@ fun sw ->
  let first = Eio_fs_unix.Held.take ~sw ~mode:`Shared lock in
  let second = Eio_fs_unix.Held.take ~sw ~mode:`Shared lock in
  Eio_fs_unix.Held.release first;
  if another_process_is_granted ~env lock then
    Alcotest.fail "a writer was granted while a reader still held the lock";
  Eio_fs_unix.Held.release first;
  if another_process_is_granted ~env lock then
    Alcotest.fail "a second release of a released reader let the lock go";
  Eio_fs_unix.Held.release second;
  if not (another_process_is_granted ~env lock) then
    Alcotest.fail "the lock was kept once its last reader let go";
  Eio_fs_unix.Held.release second;
  Eio_fs_unix.with_lock ~block:`No lock ignore

(* A reader is refused by a writer: a fiber of this process, and another
   process holding the write lock, which the refusal names. *)
let test_a_writer_refuses_a_reader () =
  with_real_dir_env @@ fun env dir ->
  let lock = dir / "lock" in
  ( Eio_fs_unix.with_lock lock @@ fun () ->
    refused_to ~holder:(this_process ()) "a reader under a fiber's writer"
      (fun () -> Eio_fs_unix.with_lock ~mode:`Shared ~block:`No lock ignore) );
  Eio.Switch.run @@ fun sw ->
  let child, release =
    holding_process ~sw ~env ~clock:(Eio.Stdenv.clock env) ~kind:"record" ~lock
  in
  refused_to
    ~holder:(Some (Eio.Process.pid child))
    "a reader under another process's writer"
    (fun () -> Eio_fs_unix.with_lock ~mode:`Shared ~block:`No lock ignore);
  Alcotest.check status "the holder let go when told" (`Exited 0) (release ())

(* Another process's reader lets this process read and refuses it a write,
   naming that reader. *)
let test_another_process_s_reader_admits_a_reader () =
  with_real_dir_env @@ fun env dir ->
  let lock = dir / "lock" in
  Eio.Switch.run @@ fun sw ->
  let child, release =
    holding_process ~sw ~env ~clock:(Eio.Stdenv.clock env) ~kind:"shared-record"
      ~lock
  in
  let granted = ref false in
  Eio_fs_unix.with_lock ~mode:`Shared ~block:`No lock (fun () ->
      granted := true);
  Alcotest.(check bool) "a reader beside another process's reader" true !granted;
  refused_to
    ~holder:(Some (Eio.Process.pid child))
    "a writer over another process's reader"
    (fun () -> Eio_fs_unix.with_lock ~block:`No lock ignore);
  Alcotest.check status "the holder let go when told" (`Exited 0) (release ())

(* A writer that waits for the readers of this process is granted once the
   last of them lets go, not before. *)
let test_a_writer_waits_for_the_last_reader () =
  with_real_dir @@ fun dir ->
  let lock = dir / "lock" in
  Eio.Switch.run @@ fun sw ->
  let first = Eio_fs_unix.Held.take ~sw ~mode:`Shared lock in
  let second = Eio_fs_unix.Held.take ~sw ~mode:`Shared lock in
  let readers = ref 2 and seen = ref (-1) in
  let waiting, now_waiting = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () ->
      Eio_fs_unix.with_lock
        ~on_wait:(fun () -> Eio.Promise.resolve now_waiting ())
        lock
        (fun () -> seen := !readers))
    (fun () ->
      Eio.Promise.await waiting;
      decr readers;
      Eio_fs_unix.Held.release first;
      Eio.Fiber.yield ();
      decr readers;
      Eio_fs_unix.Held.release second);
  Alcotest.(check int) "readers left when the writer entered" 0 !seen

(* The exclusion is the file's, not the name's: a reader over one name of a
   file refuses a writer over another name of it, a hard link. A table keyed
   by the name would grant the writer, and its leaving, a close of the file,
   would drop the reader's lock. *)
let test_a_reader_excludes_another_name_for_the_file () =
  with_real_dir_env @@ fun env dir ->
  Eio.Path.save ~create:(`Or_truncate 0o600) (dir / "lock") "";
  Unix.link
    (Eio.Path.native_exn (dir / "lock"))
    (Eio.Path.native_exn (dir / "alias"));
  Eio.Switch.run @@ fun sw ->
  let _reader = Eio_fs_unix.Held.take ~sw ~mode:`Shared (dir / "lock") in
  refused_to ~holder:(this_process ()) "a writer over another name" (fun () ->
      Eio_fs_unix.with_lock ~block:`No (dir / "alias") ignore);
  if another_process_is_granted ~env (dir / "lock") then
    Alcotest.fail "a refused writer's leaving dropped the reader's lock"

(* A probe from the readers' process names it and keeps their lock: the
   probe's descriptor is not closed while they hold the file. *)
let test_a_probe_keeps_the_readers_lock () =
  with_real_dir_env @@ fun env dir ->
  let lock = dir / "lock" in
  Eio.Switch.run @@ fun sw ->
  let _reader = Eio_fs_unix.Held.take ~sw ~mode:`Shared lock in
  (match Eio_fs_unix.probe lock with
  | `Free _ -> Alcotest.fail "a file a reader holds probed as free"
  | `Held (r : Eio_fs_unix.refusal) ->
      Alcotest.(check (option int))
        "held by this process" (this_process ()) r.holder);
  if another_process_is_granted ~env lock then
    Alcotest.fail "a probe dropped the readers' lock"

(* A reader writes no record: readers hold together, so a record would be the
   last writer's and say nothing of the others. *)
let test_a_reader_writes_no_record () =
  with_real_dir @@ fun dir ->
  let lock = dir / "lock" in
  Eio.Switch.run @@ fun sw ->
  (match Eio_fs_unix.Held.take ~sw ~mode:`Shared ~contents:"me\n" lock with
  | _ -> Alcotest.fail "a reader was taken with a record"
  | exception Invalid_argument _ -> ());
  let reader = Eio_fs_unix.Held.take ~sw ~mode:`Shared lock in
  (match Eio_fs_unix.Held.restate reader "me\n" with
  | () -> Alcotest.fail "a reader restated a record"
  | exception Invalid_argument _ -> ());
  match Eio_fs_unix.Held.release ~contents:"me\n" reader with
  | () -> Alcotest.fail "a reader left a record"
  | exception Invalid_argument _ -> ()

(* A hold names the file it holds: the device and inode of the descriptor it
   locked through, whatever its name holds afterwards. Read off the name, the
   identity would be the replacement's. *)
let test_a_hold_names_the_file_it_holds () =
  with_real_dir @@ fun dir ->
  let lock = dir / "lock" in
  Eio.Switch.run @@ fun sw ->
  let reader = Eio_fs_unix.Held.take ~sw ~mode:`Shared lock in
  let writer = Eio_fs_unix.Held.take ~sw (dir / "other") in
  let named = Eio.Path.stat ~follow:false lock in
  let other = Eio.Path.stat ~follow:false (dir / "other") in
  Eio.Path.rename lock (dir / "moved");
  Eio.Path.save ~create:(`Exclusive 0o600) lock "";
  let replacement = Eio.Path.stat ~follow:false lock in
  let id = Eio_fs_unix.Held.id reader in
  Alcotest.(check int64) "the device the reader holds" named.dev id.dev;
  Alcotest.(check int64) "the inode the reader holds" named.ino id.ino;
  if Int64.equal id.ino replacement.ino then
    Alcotest.fail "the hold names the file its name holds now";
  let id = Eio_fs_unix.Held.id writer in
  Alcotest.(check int64) "the inode the writer holds" other.ino id.ino

let suite =
  ( "lock_mode",
    [
      Alcotest.test_case "two readers are granted together" `Quick
        test_two_shared_holders_are_granted;
      Alcotest.test_case "the last reader lets the lock go" `Quick
        test_the_last_reader_lets_the_lock_go;
      Alcotest.test_case "a writer refuses a reader" `Quick
        test_a_writer_refuses_a_reader;
      Alcotest.test_case "another process's reader admits a reader" `Quick
        test_another_process_s_reader_admits_a_reader;
      Alcotest.test_case "a writer waits for the last reader" `Quick
        test_a_writer_waits_for_the_last_reader;
      Alcotest.test_case "a reader excludes another name for the file" `Quick
        test_a_reader_excludes_another_name_for_the_file;
      Alcotest.test_case "a probe keeps the readers' lock" `Quick
        test_a_probe_keeps_the_readers_lock;
      Alcotest.test_case "a reader writes no record" `Quick
        test_a_reader_writes_no_record;
      Alcotest.test_case "a hold names the file it holds" `Quick
        test_a_hold_names_the_file_it_holds;
    ] )
