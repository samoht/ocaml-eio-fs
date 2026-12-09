open Holder

let ( / ) = Eio.Path.( / )

(* What [ask lock] opens is closed by the time it returns, while another
   process holds [lock]: [asks] asks leave the process's descriptors as one
   such ask found them, at ten asks as at a hundred. *)
let asks_close_their_descriptors ask ~asks () =
  with_real_dir_env @@ fun env dir ->
  let clock = Eio.Stdenv.clock env in
  let lock = dir / "lock" in
  Eio.Switch.run @@ fun sw ->
  let _, release = holding_process ~sw ~env ~clock ~kind:"lease" ~lock in
  let descriptors () = Array.length (Sys.readdir "/dev/fd") in
  ask lock;
  let before = descriptors () in
  for _ = 1 to asks do
    ask lock
  done;
  let after = descriptors () in
  Alcotest.check status "the holder let go when told" (`Exited 0) (release ());
  Alcotest.(check int)
    (Fmt.str "descriptors open after %d asks" asks)
    before after

(* A wait cancelled once in the kernel's wait. *)
let cancelled_wait lock =
  let waiting, now_waiting = Eio.Promise.create () in
  Eio.Fiber.first
    (fun () ->
      Eio_fs_unix.Lease.with_exclusive
        ~on_wait:(fun () -> Eio.Promise.resolve now_waiting ())
        lock
        (fun _ -> Alcotest.fail "a held lease was granted"))
    (fun () -> Eio.Promise.await waiting)

(* A shared take tried without waiting, as a look at a ledger's slot is. *)
let refused_look lock =
  match Eio_fs_unix.Lease.with_shared ~block:`No lock ignore with
  | () -> Alcotest.fail "a held lease was granted"
  | exception Eio_fs_unix.Lock_unavailable _ -> ()

let require what b = Alcotest.(check bool) what true b

let refused f =
  match f () with
  | () -> false
  | exception Eio_fs_unix.Lock_unavailable _ -> true

let rec reap pid =
  match Unix.waitpid [] pid with
  | result -> result
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> reap pid

(* Exits as this executable's [mode] does over [path]: 0 when it took the lock,
   3 when another holder refused it. *)
let probe mode path =
  let exe = Sys.executable_name in
  let pid =
    Unix.create_process exe [| exe; mode; path |] Unix.stdin Unix.stdout
      Unix.stderr
  in
  snd (reap pid)

let probe_lock path expected =
  Alcotest.check status "a native record lock probe" (`Exited expected)
    (match probe "--try-eio-fs-lock" (Eio.Path.native_exn path) with
    | Unix.WEXITED n -> `Exited n
    | Unix.WSIGNALED n | Unix.WSTOPPED n -> `Signaled n)

let probe_with_lock path expected =
  Alcotest.check status "a with_lock probe" (`Exited expected)
    (match probe "--try-eio-fs-with-lock" path with
    | Unix.WEXITED n -> `Exited n
    | Unix.WSIGNALED n | Unix.WSTOPPED n -> `Signaled n)

(* A POSIX holder of the inode refuses a reader, through the path and through
   a hard link; a reader that unlocked does not drop a later POSIX holder when
   its callback closes its descriptor. *)
let posix_holders () =
  with_real_dir_env @@ fun env dir ->
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 2. @@ fun () ->
  let lock = dir / "lease" and alias = dir / "alias" in
  Eio_fs_unix.with_lock lock (fun () -> ());
  Unix.link (Eio.Path.native_exn lock) (Eio.Path.native_exn alias);
  Eio_fs_unix.with_lock lock (fun () ->
      List.iter
        (fun path ->
          require "a POSIX holder refuses a reader"
            (refused (fun () ->
                 Eio_fs_unix.Lease.with_shared ~block:`No path ignore));
          probe_lock lock 3)
        [ lock; alias ]);
  probe_lock lock 0;
  List.iter
    (fun reader_path ->
      let unlocked, announce_unlock = Eio.Promise.create () in
      let writer_started, announce_writer = Eio.Promise.create () in
      let reader_closed, announce_close = Eio.Promise.create () in
      Eio.Fiber.both
        (fun () ->
          Eio_fs_unix.Lease.with_shared reader_path (fun lease ->
              Eio_fs_unix.Lease.unlock lease;
              Eio.Promise.resolve announce_unlock ();
              Eio.Promise.await writer_started);
          Eio.Promise.resolve announce_close ())
        (fun () ->
          Eio.Promise.await unlocked;
          Eio_fs_unix.with_lock ~block:`No lock (fun () ->
              Eio.Promise.resolve announce_writer ();
              Eio.Promise.await reader_closed;
              probe_lock lock 3)))
    [ lock; alias ]

(* Independent readers overlap and each excludes a writer; unlocking one
   leaves the other's hold. *)
let readers_overlap () =
  with_real_dir_env @@ fun _env dir ->
  let lock = dir / "lease" and alias = dir / "alias" in
  Eio_fs_unix.with_lock lock (fun () -> ());
  Unix.link (Eio.Path.native_exn lock) (Eio.Path.native_exn alias);
  let exclusive () = Eio_fs_unix.Lease.with_exclusive ~block:`No lock ignore in
  let entered = ref false in
  Eio_fs_unix.Lease.with_shared ~block:`No lock (fun first ->
      require "a reader refuses an exclusive take" (refused exclusive);
      List.iter
        (fun path ->
          require "a reader refuses a POSIX writer"
            (refused (fun () ->
                 Eio_fs_unix.with_lock ~block:`No path (fun () -> ()))))
        [ lock; alias ];
      Eio_fs_unix.Lease.with_shared ~block:`No lock (fun second ->
          entered := true;
          require "two readers refuse an exclusive take" (refused exclusive);
          Eio_fs_unix.Lease.unlock second;
          require "an unlock keeps the other reader's hold" (refused exclusive));
      require "the readers overlapped" !entered;
      Eio_fs_unix.Lease.unlock first;
      exclusive ());
  exclusive ()

(* A reader's callback return closes its descriptor without unlocking it: a
   duplicate keeps the hold until its own close; an unlock drops it. *)
let duplicates_hold () =
  with_real_dir_env @@ fun _env dir ->
  let lock = dir / "lease" in
  Eio_fs_unix.with_lock lock (fun () -> ());
  let exclusive () = Eio_fs_unix.Lease.with_exclusive ~block:`No lock ignore in
  let dup what lease =
    Eio_unix.Fd.use_exn what (Eio_fs_unix.Lease.fd lease) (fun fd ->
        Unix.dup ~cloexec:true fd)
  in
  let inherited = Eio_fs_unix.Lease.with_shared lock (dup "callback close") in
  Fun.protect
    ~finally:(fun () -> Unix.close inherited)
    (fun () ->
      require "a duplicate keeps the reader's hold" (refused exclusive);
      probe_with_lock (Eio.Path.native_exn lock) 3);
  exclusive ();
  let unlocked =
    Eio_fs_unix.Lease.with_shared lock (fun lease ->
        let copy = dup "unlock" lease in
        Eio_fs_unix.Lease.unlock lease;
        exclusive ();
        copy)
  in
  Fun.protect ~finally:(fun () -> Unix.close unlocked) exclusive

(* A reader waits behind a holder without entering its callback when
   cancelled, and refuses an absent or nonregular rendezvous. *)
let waits_and_refusals () =
  with_real_dir_env @@ fun _env dir ->
  let lock = dir / "lease" and alias = dir / "alias" in
  Eio_fs_unix.with_lock lock (fun () -> ());
  Unix.link (Eio.Path.native_exn lock) (Eio.Path.native_exn alias);
  let cancelled_reader ~block path =
    let waited, wake = Eio.Promise.create () in
    let entered = ref false in
    Eio.Fiber.first
      (fun () ->
        Eio_fs_unix.Lease.with_shared ~block
          ~on_wait:(fun () -> Eio.Promise.resolve wake ())
          path
          (fun _ -> entered := true))
      (fun () -> Eio.Promise.await waited);
    not !entered
  in
  Eio_fs_unix.Lease.with_exclusive lock (fun _ ->
      require "an exclusive holder refuses a reader"
        (refused (fun () ->
             Eio_fs_unix.Lease.with_shared ~block:`No lock ignore));
      require "a cancelled reader never enters its callback"
        (cancelled_reader ~block:`Yes lock));
  Eio_fs_unix.with_lock lock (fun () ->
      require "a Fibers reader waits out a POSIX holder"
        (cancelled_reader ~block:`Fibers alias);
      probe_lock lock 3);
  Eio_fs_unix.Lease.with_shared ~block:(`For 0.5) lock ignore;
  Eio_fs_unix.Lease.with_exclusive ~block:`No lock ignore;
  require "Never refuses an absent rendezvous"
    (match
       Eio_fs_unix.Lease.with_shared ~create:`Never (dir / "absent") ignore
     with
    | () -> false
    | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> true);
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "target") "unchanged";
  Eio.Path.symlink ~link_to:"target" (dir / "link");
  Eio.Path.mkdir ~perm:0o700 (dir / "directory");
  Unix.mkfifo (Eio.Path.native_exn (dir / "fifo")) 0o600;
  List.iter
    (fun name ->
      require
        ("a reader refuses a nonregular rendezvous: " ^ name)
        (match Eio_fs_unix.Lease.with_shared ~block:`No (dir / name) ignore with
        | () -> false
        | exception
            Eio.Io
              ( Eio.Fs.E
                  (Eio.Fs.Permission_denied (Eio_fs_unix.Not_a_lock_file _)),
                _ ) ->
            true))
    [ "link"; "directory"; "fifo" ];
  Alcotest.(check string)
    "a refusal leaves the symlink's target" "unchanged"
    (Eio.Path.load (dir / "target"))

(* An owner's lease, exclusive or shared, is held by a process that inherited
   its descriptor after the owner's callback returned, until that process
   ends. *)
let inherited ~take () =
  Holder.with_real_dir_env @@ fun _env dir ->
  let lock = dir / "lease" in
  let wait_child pid =
    let rec loop () =
      match Unix.waitpid [] pid with
      | answer -> answer
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
    in
    loop ()
  in
  let child =
    take lock @@ fun lease ->
    let fd =
      Eio_unix.Fd.use_exn "test inherited lease"
        (Eio_fs_unix.Lease.fd lease)
        Fun.id
    in
    Unix.clear_close_on_exec fd;
    (* The child says it runs, holding the inherited descriptor, with one
       byte on [announced]. *)
    let announced, announce = Unix.pipe ~cloexec:true () in
    Fun.protect ~finally:(fun () -> Unix.close announced) @@ fun () ->
    let pid =
      Fun.protect
        ~finally:(fun () ->
          Unix.close announce;
          Unix.set_close_on_exec fd)
        (fun () ->
          Unix.create_process Sys.executable_name
            [| Sys.executable_name; "--hold-eio-fs-lease" |]
            Unix.stdin announce Unix.stderr)
    in
    Eio_unix.await_readable announced;
    let said = Bytes.create 1 in
    if Unix.read announced said 0 1 <> 1 || Bytes.get said 0 <> 'R' then begin
      (try Unix.kill pid Sys.sigterm with Unix.Unix_error _ -> ());
      ignore (wait_child pid);
      Alcotest.fail "lease child ended before it said it runs"
    end;
    pid
  in
  let reaped = ref false in
  Fun.protect
    ~finally:(fun () ->
      if not !reaped then begin
        (try Unix.kill child Sys.sigterm with Unix.Unix_error _ -> ());
        ignore (wait_child child)
      end)
    (fun () ->
      (match Eio_fs_unix.Lease.with_exclusive ~block:`No lock (fun _ -> ()) with
      | () -> Alcotest.fail "inherited descriptor did not retain the lease"
      | exception Eio_fs_unix.Lock_unavailable _ -> ());
      Unix.kill child Sys.sigterm;
      let _, status = wait_child child in
      reaped := true;
      (match status with
      | Unix.WSIGNALED n when Int.equal n Sys.sigterm -> ()
      | Unix.WEXITED n -> Alcotest.failf "lease child exited %d" n
      | Unix.WSIGNALED n -> Alcotest.failf "lease child took signal %d" n
      | Unix.WSTOPPED n -> Alcotest.failf "lease child stopped by %d" n);
      Eio_fs_unix.Lease.with_exclusive ~block:`No lock (fun _ -> ()))

(* Another process, this executable run with [args], with a pipe on its
   standard input and one on its standard output. *)
let spawned args =
  let exe = Sys.executable_name in
  let stdin_r, stdin_w = Unix.pipe ~cloexec:true () in
  let stdout_r, stdout_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process exe
      (Array.of_list (exe :: args))
      stdin_r stdout_w Unix.stderr
  in
  Unix.close stdin_r;
  Unix.close stdout_w;
  (pid, stdin_w, stdout_r)

(* One byte read from [fd], waiting as long as it takes, past signals. *)
let rec read_byte fd =
  let b = Bytes.create 1 in
  match Unix.read fd b 0 1 with
  | 1 -> Some (Bytes.get b 0)
  | _ -> None
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> read_byte fd

let ended = function
  | Unix.WEXITED n -> `Exited n
  | Unix.WSIGNALED n | Unix.WSTOPPED n -> `Signaled n

(* A wait for a lease's holders to let go holds nothing once the kernel
   answers it, whether its fiber runs again or not: the waiting domain is held
   in a blocking read, the holder lets go, and another process's exclusive
   take of the lease is granted, which ends that read. A wait that kept the
   kernel's shared grant until its fiber ran would hold the take off for as
   long as the domain does not run, as a reader's busy domain did to a check's
   take of its lease. *)
let await_free_holds_nothing () =
  with_real_dir_env @@ fun _env dir ->
  let lock = dir / "lock" in
  let path = Eio.Path.native_exn lock in
  let holder, release, said =
    spawned [ "--hold-until-release"; "lease"; path ]
  in
  Alcotest.(check (option char))
    "the holder holds the lease" (Some 'R') (read_byte said);
  let resume_r, resume_w = Unix.pipe ~cloexec:true () in
  let taken = ref None in
  let waiting, now_waiting = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () ->
      Eio_fs_unix.Lease.await_free
        ~on_wait:(fun () -> Eio.Promise.resolve now_waiting ())
        lock)
    (fun () ->
      Eio.Promise.await waiting;
      let take =
        Thread.create
          (fun () ->
            ignore (Unix.write_substring release "X" 0 1 : int);
            ignore (reap holder : int * Unix.process_status);
            let taker, input, output =
              spawned [ "--take-eio-fs-lease"; path ]
            in
            let status = ended (snd (reap taker)) in
            Unix.close input;
            Unix.close output;
            taken := Some status;
            ignore (Unix.write_substring resume_w "T" 0 1 : int))
          ()
      in
      Alcotest.(check (option char))
        "the domain resumes once the take is granted" (Some 'T')
        (read_byte resume_r);
      Thread.join take);
  List.iter Unix.close [ release; said; resume_r; resume_w ];
  Alcotest.(check (option status))
    "another process takes the lease while the waiter's domain does not run"
    (Some (`Exited 0))
    !taken

(* [lookers] fibers of this process waiting for the release of one lease
   another process holds make one kernel request between them, at two
   lookers as at eight, and each returns once the holder lets go. A request
   per looker, a thread and a pipe each, is what a ledger's asks paid for
   each slot another process held. *)
let lookers_share_one_request ~lookers () =
  with_real_dir_env @@ fun env dir ->
  let clock = Eio.Stdenv.clock env in
  let lock = dir / "lock" in
  Eio.Switch.run @@ fun sw ->
  let _, release = holding_process ~sw ~env ~clock ~kind:"lease" ~lock in
  let before = Eio_fs_unix.Lease.kernel_requests () in
  let waiting = List.init lookers (fun _ -> Eio.Promise.create ()) in
  let returned = ref 0 in
  Eio.Fiber.both
    (fun () ->
      Eio.Fiber.List.iter
        (fun (_, now_waiting) ->
          Eio_fs_unix.Lease.await_free
            ~on_wait:(fun () -> Eio.Promise.resolve now_waiting ())
            lock;
          incr returned)
        waiting)
    (fun () ->
      List.iter (fun (w, _) -> Eio.Promise.await w) waiting;
      Alcotest.(check int)
        (Fmt.str "kernel requests for %d lookers" lookers)
        1
        (Eio_fs_unix.Lease.kernel_requests () - before);
      Alcotest.check status "the holder let go when told" (`Exited 0)
        (release ()));
  Alcotest.(check int) "every looker returned" lookers !returned

(* A shared lease or a look under a wrapper over a real directory opens its
   rendezvous for reading, and a file the wrapper opens for reading carries no
   descriptor of the base's; the lease is flock(2) on a descriptor, kernel
   state the wrapper does not model, so it is taken on the base's file. A
   reader of a store under a power-cut schedule otherwise cannot read a
   lease at all. *)
let under_a_wrapper () =
  with_real_dir_env @@ fun _env dir ->
  Eio.Path.save ~create:(`Exclusive 0o600) (dir / "lease") "";
  List.iter
    (fun (name, wrapped) ->
      Eio_fs_unix.Lease.with_shared ~block:`No ~create:`Never (wrapped / "lease")
        (fun _ -> ());
      Alcotest.(check unit)
        (name ^ ": a look at a free lease")
        ()
        (Eio_fs_unix.Lease.await_free (wrapped / "lease")))
    [
      ( "schedule",
        (Eio_fs.Chaos.wrap Eio_fs.Chaos.Schedule.empty dir
          :> Eio.Fs.dir_ty Eio.Path.t) );
      ( "crash model",
        (Eio_fs.Chaos.Crash.wrap (Eio_fs.Chaos.Crash.v ()) dir
          :> Eio.Fs.dir_ty Eio.Path.t) );
    ]

let suite =
  ( "lease",
    [
      Alcotest.test_case "10 cancelled waits close their descriptors" `Quick
        (asks_close_their_descriptors cancelled_wait ~asks:10);
      Alcotest.test_case "100 cancelled waits close their descriptors" `Quick
        (asks_close_their_descriptors cancelled_wait ~asks:100);
      Alcotest.test_case "10 refused looks close their descriptors" `Quick
        (asks_close_their_descriptors refused_look ~asks:10);
      Alcotest.test_case "100 refused looks close their descriptors" `Quick
        (asks_close_their_descriptors refused_look ~asks:100);
      Alcotest.test_case "a wait for a lease's release holds nothing" `Quick
        await_free_holds_nothing;
      Alcotest.test_case "2 lookers share one kernel request" `Quick
        (lookers_share_one_request ~lookers:2);
      Alcotest.test_case "8 lookers share one kernel request" `Quick
        (lookers_share_one_request ~lookers:8);
      Alcotest.test_case "a POSIX holder refuses a reader" `Quick posix_holders;
      Alcotest.test_case "readers overlap and refuse a writer" `Quick
        readers_overlap;
      Alcotest.test_case "a duplicate keeps a reader's hold" `Quick
        duplicates_hold;
      Alcotest.test_case "a reader's waits and refusals" `Quick
        waits_and_refusals;
      Alcotest.test_case "a lease follows its inherited descriptor" `Quick
        (inherited ~take:(fun lock f -> Eio_fs_unix.Lease.with_exclusive lock f));
      Alcotest.test_case "a reader follows its inherited descriptor" `Quick
        (inherited ~take:(fun lock f -> Eio_fs_unix.Lease.with_shared lock f));
      Alcotest.test_case "a shared lease and a look under a wrapper" `Quick
        under_a_wrapper;
    ] )
