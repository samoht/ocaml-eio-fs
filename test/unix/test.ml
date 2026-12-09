let hold_lease_arg = "--hold-eio-fs-lease"
let held_lock_arg = "--hold-eio-fs-lock-until-release"

let held_lock path =
  let fd = Unix.openfile path [ Unix.O_CREAT; Unix.O_RDWR ] 0o600 in
  Fun.protect ~finally:(fun () -> Unix.close fd) @@ fun () ->
  Unix.lockf fd Unix.F_LOCK 0;
  output_char stdout 'R';
  flush stdout;
  match Unix.select [ Unix.stdin ] [] [] 10.0 with
  | [], _, _ -> failwith "lock holder release timed out"
  | _ ->
      let release = Bytes.create 1 in
      if
        Unix.read Unix.stdin release 0 1 <> 1
        || not (Char.equal (Bytes.get release 0) 'X')
      then failwith "lock holder expected explicit release"

(* Holds the inherited lease until killed, having said it runs. *)
let hold_lease () =
  output_char stdout 'R';
  flush stdout;
  while true do
    Unix.sleep 3600
  done

let until_release_arg = "--hold-until-release"

(* Holds [path] by [kind], [record] for the POSIX record lock, [shared-record]
   for its read lock, [lease] for the BSD [flock] and [presence] for
   {!Eio_fs_unix.Presence.hold}, says ['R'] on standard output, and lets go once ['X']
   arrives on standard input: exit 0. A holder that hears nothing for five
   seconds lets go by exiting 3, so a case whose wait answered only at that
   release reads it from the exit. *)
let hold_until_release kind path =
  let await_release () =
    output_char stdout 'R';
    flush stdout;
    match Unix.select [ Unix.stdin ] [] [] 5.0 with
    | [], _, _ -> 3
    | _ ->
        let release = Bytes.create 1 in
        if
          Unix.read Unix.stdin release 0 1 = 1
          && Char.equal (Bytes.get release 0) 'X'
        then 0
        else 4
  in
  let code =
    match kind with
    | "record" ->
        let fd = Unix.openfile path [ Unix.O_CREAT; Unix.O_RDWR ] 0o600 in
        Unix.lockf fd Unix.F_LOCK 0;
        let code = await_release () in
        Unix.close fd;
        code
    | "shared-record" ->
        let fd = Unix.openfile path [ Unix.O_CREAT; Unix.O_RDWR ] 0o600 in
        Unix.lockf fd Unix.F_RLOCK 0;
        let code = await_release () in
        Unix.close fd;
        code
    | "lease" ->
        Eio_main.run @@ fun env ->
        Eio_fs_unix.Lease.with_exclusive ~block:`No
          Eio.Path.(Eio.Stdenv.fs env / path)
          (fun _ -> await_release ())
    | "presence" ->
        Eio_main.run @@ fun env ->
        Eio.Switch.run @@ fun sw ->
        Eio_fs_unix.Presence.hold ~sw Eio.Path.(Eio.Stdenv.fs env / path);
        await_release ()
    | _ -> 5
  in
  exit code

let exit_holding_arg = "--exit-holding-eio-fs-lease"

(* Takes the lease over [path] and exits holding it, unwinding nothing and
   running no [at_exit]: the kernel closes the descriptor, and the lease with
   it. *)
let exit_holding path =
  Eio_main.run @@ fun env ->
  Eio_fs_unix.Lease.with_exclusive ~block:`No
    Eio.Path.(Eio.Stdenv.fs env / path)
    (fun _ -> Unix._exit 0)

let gated_taker_arg = "--take-gated-eio-fs-lease"

(* Another process's take of the lease over [path] through [gate], without
   waiting: on a line on standard input it answers [taken] or [refused] on
   standard output, then holds what it took until its standard input ends. *)
let gated_taker gate path =
  Eio_main.run @@ fun env ->
  let fs = Eio.Stdenv.fs env in
  ignore (In_channel.input_line stdin : string option);
  match
    Eio_fs_unix.Lease.with_exclusive
      ~gate:Eio.Path.(fs / gate)
      ~block:`No
      Eio.Path.(fs / path)
      (fun _ ->
        print_endline "taken";
        ignore (In_channel.input_all stdin : string))
  with
  | () -> ()
  | exception Eio_fs_unix.Lock_unavailable _ -> print_endline "refused"

let taker_arg = "--take-eio-fs-lease"

(* Another process's exclusive take of the lease over [path], waiting for its
   holders as long as they hold it: exit 0 once taken. *)
let taker path =
  Eio_main.run @@ fun env ->
  Eio_fs_unix.Lease.with_exclusive ~block:`Yes
    Eio.Path.(Eio.Stdenv.fs env / path)
    (fun _ -> exit 0)

let lease_test_arg = "--test-inherited-lease"
let try_lock_arg = "--try-eio-fs-lock"

(* Exit 0 when the record lock over [path] is granted to this process, 3 when
   another process holds it. *)
let try_lock ?(command = Unix.F_TLOCK) path =
  let fd = Unix.openfile path [ Unix.O_RDWR ] 0o600 in
  match Unix.lockf fd command 0 with
  | () -> exit 0
  | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EACCES), _, _) -> exit 3

let try_read_lock_arg = "--try-eio-fs-read-lock"

(* Exit 0 when the record read lock over [path] is granted to this process, 3
   when another process holds a write lock. *)
let try_read_lock path = try_lock ~command:Unix.F_TRLOCK path

let try_with_lock path =
  let code =
    Eio_main.run @@ fun env ->
    match
      Eio_fs_unix.with_lock ~block:`No
        Eio.Path.(Eio.Stdenv.fs env / path)
        (fun () -> ())
    with
    | () -> 0
    | exception Eio_fs_unix.Lock_unavailable _ -> 3
  in
  exit code

let () =
  match Array.to_list Sys.argv with
  | [ _; "--try-eio-fs-with-lock"; path ] -> try_with_lock path
  | [ _; arg; path ] when String.equal arg held_lock_arg -> held_lock path
  | [ _; arg; kind; path ] when String.equal arg until_release_arg ->
      hold_until_release kind path
  | [ _; arg ] when String.equal arg hold_lease_arg -> hold_lease ()
  | [ _; arg; path ] when String.equal arg try_lock_arg -> try_lock path
  | [ _; arg; path ] when String.equal arg try_read_lock_arg ->
      try_read_lock path
  | [ _; arg; path ] when String.equal arg exit_holding_arg -> exit_holding path
  | [ _; arg; path ] when String.equal arg taker_arg -> taker path
  | [ _; arg; gate; path ] when String.equal arg gated_taker_arg ->
      gated_taker gate path
  | [ _; arg; name ] when String.equal arg Holder.no_ctty_arg ->
      Holder.open_without_ctty name
  | [ _; arg ] when String.equal arg lease_test_arg ->
      Sys.argv.(1) <- "test";
      Alcotest.run "eio-fs.unix.lease"
        [ Test_eio_fs_unix.lease_suite; Test_lease.suite ]
  | _ ->
      Alcotest.run "eio-fs.unix"
        [
          Test_eio_fs_unix.suite;
          Test_lock.suite;
          Test_lease.suite;
          Test_link.suite;
          Test_hard_link.suite;
          Test_set_times.suite;
          Test_mkfifo.suite;
          Test_access.suite;
          Test_realpath.suite;
          Test_open_terminal.suite;
          Test_grant.suite;
          Test_clone_files.suite;
          Test_publish_files.suite;
          Test_remove_files.suite;
          Test_batch.suite;
          Test_inline.suite;
          Test_volume.suite;
          Test_extents.suite;
          Test_lock_mode.suite;
          Test_error.suite;
        ]
