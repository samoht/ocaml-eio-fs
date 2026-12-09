(* What the cases of this executable share: a fresh directory of the real
   file system, another process holding a lock in it, and a fresh session
   opening a terminal. *)

let with_real_dir_env fn =
  Eio_main.run @@ fun env ->
  let fs = Eio.Stdenv.fs env in
  let dir = Filename.temp_file "eio-fs-sync-dir" "" in
  Sys.remove dir;
  Eio.Path.mkdir ~perm:0o755 Eio.Path.(fs / dir);
  Fun.protect ~finally:(fun () ->
      Eio.Path.rmtree ~missing_ok:true Eio.Path.(fs / dir))
  @@ fun () -> fn env (Eio.Path.(fs / dir) :> Eio.Fs.dir_ty Eio.Path.t)

(* A process holding [lock] by [kind] ([test.ml], [hold_until_release]), and
   [release], which tells it to let go and returns how it ended: [`Exited 0]
   when it let go at [release], [`Exited 3] when it let go at its own
   five-second bound. *)
let holding_process ~sw ~env ~clock ~kind ~lock =
  let manager = Eio.Stdenv.process_mgr env in
  let input, release = Eio.Process.pipe ~sw manager in
  let ready, output = Eio.Process.pipe ~sw manager in
  let self = Sys.executable_name in
  let child =
    Eio.Process.spawn ~sw manager ~stdin:input ~stdout:output ~executable:self
      [ self; "--hold-until-release"; kind; Eio.Path.native_exn lock ]
  in
  Eio.Resource.close input;
  Eio.Resource.close output;
  let announced = Cstruct.create 1 in
  Eio.Time.with_timeout_exn clock 5.0 (fun () ->
      Eio.Flow.read_exact ready announced);
  Alcotest.(check char)
    "the other process holds the lock" 'R'
    (Cstruct.get_char announced 0);
  ( child,
    fun () ->
      (try Eio.Flow.copy_string "X" release with Eio.Io _ -> ());
      Eio.Resource.close release;
      Eio.Time.with_timeout_exn clock 5.0 (fun () -> Eio.Process.await child) )

let status =
  Alcotest.testable
    (fun ppf -> function
      | `Exited n -> Fmt.pf ppf "exited %d" n
      | `Signaled n -> Fmt.pf ppf "signalled %d" n)
    ( = )

let no_ctty_arg = "--open-terminal-without-ctty"

(* Starts a session of its own, which has no controlling terminal, opens the
   terminal device [name] through {!Eio_fs_unix.open_terminal}, and exits 0
   when the session still has no controlling terminal, 1 when the open gave it
   one. [/dev/tty] opens only on a controlling terminal. *)
let open_without_ctty name =
  ignore (Unix.setsid () : int);
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let _ : Eio_unix.File.rw_ty Eio.Resource.t =
    Eio_fs_unix.open_terminal ~sw Eio.Path.(Eio.Stdenv.fs env / name)
  in
  match Unix.openfile "/dev/tty" [ Unix.O_RDWR ] 0 with
  | fd ->
      Unix.close fd;
      exit 1
  | exception Unix.Unix_error (Unix.ENXIO, _, _) -> exit 0
