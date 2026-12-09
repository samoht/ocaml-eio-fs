(** What the cases of this executable share: a fresh directory, another process
    holding a lock, how a process ended, and a fresh session opening a terminal.
*)

val with_real_dir_env :
  (Eio_unix.Stdenv.base -> Eio.Fs.dir_ty Eio.Path.t -> 'a) -> 'a
(** [with_real_dir_env fn] is [fn env dir], [dir] a fresh directory of the real
    file system, removed once [fn] returns. *)

val holding_process :
  sw:Eio.Switch.t ->
  env:Eio_unix.Stdenv.base ->
  clock:_ Eio.Time.clock ->
  kind:string ->
  lock:_ Eio.Path.t ->
  Eio_unix.Process.ty Eio.Resource.t
  * (unit -> [ `Exited of int | `Signaled of int ])
(** [holding_process ~sw ~env ~clock ~kind ~lock] is another process holding
    [lock] by [kind], ["record"], ["shared-record"], ["lease"] or ["presence"]
    ([hold_until_release] in [test.ml]), once it said it holds it, and the
    function that tells it to let go and answers how it ended: [`Exited 0] when
    it let go then, [`Exited 3] when it let go at its own five-second bound. *)

val status : [ `Exited of int | `Signaled of int ] Alcotest.testable
(** [status] compares how a process ended. *)

val no_ctty_arg : string
(** [no_ctty_arg] is the argument that runs this executable as
    {!open_without_ctty}. *)

val open_without_ctty : string -> 'a
(** [open_without_ctty name] starts a new session, opens the terminal device
    [name] with {!Eio_fs_unix.open_terminal}, and exits 0 when the session has
    no controlling terminal after the open, 1 when it has one. *)
