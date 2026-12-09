open Posix

type flock_mode = Exclusive | Shared

external flock_native : Unix.file_descr -> flock_mode -> bool -> unit
  = "caml_eio_fs_flock"

external flock_unlock_native : Unix.file_descr -> unit
  = "caml_eio_fs_flock_unlock"

type flock_wait

(* What a blocking request asks: a [Look] is a shared request let go as it is
   granted. *)
type flock_request = Hold of flock_mode | Look

external flock_wait_start :
  Unix.file_descr -> Unix.file_descr -> flock_request -> flock_wait
  = "caml_eio_fs_flock_wait_start"

external flock_wait_end : flock_wait -> bool -> bool
  = "caml_eio_fs_flock_wait_end"

external flock_wait_answered : flock_wait -> bool
  = "caml_eio_fs_flock_wait_answered"

external record_lock_holder : Unix.file_descr -> int
  = "caml_eio_fs_record_lock_holder"

external pread_head : Unix.file_descr -> int -> string
  = "caml_eio_fs_pread_head"

type record_lock_wait

external record_lock_wait_start :
  Unix.file_descr -> Unix.file_descr -> bool -> record_lock_wait
  = "caml_eio_fs_record_lock_wait_start"

external record_lock_wait_end : record_lock_wait -> bool -> bool
  = "caml_eio_fs_record_lock_wait_end"

(* The directory beneath every wrapper, the crash model's too, for a lock: a
   flock(2) is kernel state on a descriptor, which neither wrapper models,
   and a file either opens for reading carries none of its base's. *)
let rec base_dir dir =
  match Eio_fs.Chaos.base_dir dir with
  | Some base -> base_dir base
  | None -> (
      match Eio_fs.Chaos.Crash.base_dir dir with
      | Some base -> base_dir base
      | None -> dir)

type refusal = { path : string; holder : int option; record : string }

exception Lock_unavailable of refusal

(* What the holder wrote: the record's first line that is not blank. *)
let pp_doing f record =
  match
    List.find_opt
      (fun l -> String.trim l <> "")
      (String.split_on_char '\n' record)
  with
  | Some line -> Fmt.pf f ": %s" (String.trim line)
  | None -> ()

(* POSIX record locks belong to a process, so the kernel never names this
   process as the holder: this process is named only for a fiber's hold. *)
let pp_refusal f { path; holder; record } =
  match holder with
  | Some pid when pid = Unix.getpid () ->
      Fmt.pf f "%s is held by another fiber of this process%a" path pp_doing
        record
  | Some pid -> Fmt.pf f "%s is held by process %d" path pid
  | None -> Fmt.pf f "%s is held" path

let () =
  Printexc.register_printer (function
    | Lock_unavailable refusal ->
        Fmt.kstr Option.some "Eio_fs_unix.Lock_unavailable: %a" pp_refusal
          refusal
    | _ -> None)

(* The holder's record is read without the lock, so it is bounded: a record
   longer than a diagnostic is cut, not a cost the asker pays in full. *)
let record_bound = 4096

let read_record file =
  let buf = Cstruct.create record_bound in
  let rec fill off =
    if off >= record_bound then off
    else
      match
        Eio.File.pread file ~file_offset:(Optint.Int63.of_int off)
          [ Cstruct.shift buf off ]
      with
      | 0 -> off
      | got -> fill (off + got)
      | exception End_of_file -> off
  in
  match fill 0 with
  | got -> Cstruct.to_string ~len:got buf
  | exception Eio.Io _ -> ""

(* The holder's record read through [file], or through [unix], the Unix
   descriptor an ask keeps open with [Eio_unix.Fd.use]: an Eio read would take
   a use of its own, which a close by the holder refuses even while the ask's
   use keeps the descriptor open. *)
let read_held_record file = function
  | None -> read_record file
  | Some unix -> (
      try pread_head unix record_bound with Unix.Unix_error _ -> "")

(* A fiber holder is this process; another process's hold is named by the
   kernel, and [None] means it let go before it could be asked. *)
let refusal ~name ~holder file =
  Lock_unavailable { path = name; holder; record = read_record file }

let held_by_a_fiber () = Some (Unix.getpid ())

let held_by_a_process fd =
  match record_lock_holder fd with
  | 0 -> None
  | pid -> Some pid
  | exception Unix.Unix_error _ -> None

(* The fiber exclusion is keyed by device and inode, not by a name: two names
   can reach one file (a hard link), and POSIX record locks do not exclude
   within a process. The file stays open while its key is in use, so no inode
   number is reused under the table. *)
type file_id = int64 * int64
(** The device and inode a record lock is held on. *)

(* A look's kernel request, shared by every fiber of this process that waits
   for the release of one file ([local_lock.look]): the request is made on a
   descriptor of its own, a duplicate of the first waiter's, so no waiter's
   leaving closes it under the thread; the last to leave joins it. *)
type look_wait = {
  look_fd : Unix.file_descr;
  answered : Unix.file_descr;
  notify : Unix.file_descr;
  wait : flock_wait;
  mutable waiters : int;
  mutable outcome : (unit, exn) result option;
      (** The thread's answer, once a waiter woken by it joined the thread. *)
}

(* The record read lock the readers of one file in this process hold. The lock
   is the process's, so they share it: the reader that finds none takes it and
   the last to leave lets it go. *)
type record_readers =
  | Idle  (** No reader holds or asks for the record lock. *)
  | Asking
      (** A reader asks the kernel for it, or the last lets it go: brief. *)
  | Waiting of refusal
      (** A reader waits for another process, which [refusal] names. *)
  | Reading of { fd : Unix.file_descr option; mutable count : int }
      (** [count] readers hold it through [fd], a descriptor of their own, or
          through none on a process-local backend. *)

type local_lock = {
  mutex : Eio.Mutex.t;
  mutable users : int;
  mutable readers : int;
  changed : Eio.Condition.t;
  mutable holding : bool;
      (** A fiber holds [mutex] and may hold the record lock. *)
  mutable parked : Unix.file_descr list;
      (** Descriptors on the file that other callers let go of while it was
          held, closed by the holder once its record lock is released. *)
  mutable file : Eio.File.ro_ty Eio.Resource.t option;
      (** The holder's own descriptor on the file, once it has opened it: an ask
          from this process reads it rather than opening one of its own. *)
  mutable look : look_wait option;
      (** The kernel request a new look at the file joins, while it is not
          answered. *)
  mutable record_readers : record_readers;
}

let local_locks : (file_id, local_lock) Hashtbl.t = Hashtbl.create 16
let entry_gates : (string, local_lock) Hashtbl.t = Hashtbl.create 16
let tables_mutex = Stdlib.Mutex.create ()

(* A mutex per key, kept only while a caller uses it. *)
let shared_mutex table key =
  Stdlib.Mutex.protect tables_mutex @@ fun () ->
  match Hashtbl.find_opt table key with
  | Some lock ->
      lock.users <- lock.users + 1;
      lock
  | None ->
      let lock =
        {
          mutex = Eio.Mutex.create ();
          users = 1;
          readers = 0;
          changed = Eio.Condition.create ();
          holding = false;
          parked = [];
          file = None;
          look = None;
          record_readers = Idle;
        }
      in
      Hashtbl.add table key lock;
      lock

let done_with_shared_mutex table key lock =
  Stdlib.Mutex.protect tables_mutex @@ fun () ->
  lock.users <- lock.users - 1;
  if lock.users = 0 then Hashtbl.remove table key

let use_shared_mutex table key fn =
  let lock = shared_mutex table key in
  Fun.protect
    ~finally:(fun () -> done_with_shared_mutex table key lock)
    (fun () -> fn lock)

let use_local_lock (key : file_id) fn = use_shared_mutex local_locks key fn

(* POSIX drops every record lock a process holds on a file when the process
   closes any descriptor for it, so a caller that leaves without the fiber
   mutex -- refused, out of patience, cancelled -- never closes its descriptor
   while a fiber of this process holds the file: it hands the descriptor to
   that holder, which closes it once its own record lock is released. The
   readers of the file hold it from the first ask to the last unlock. *)
let holds_the_file local =
  local.holding
  ||
  match local.record_readers with
  | Idle -> false
  | Asking | Waiting _ | Reading _ -> true

let let_go_of local file =
  match Eio_unix.Resource.fd_opt file with
  | None -> ()
  | Some fd -> (
      let park =
        Stdlib.Mutex.protect tables_mutex @@ fun () -> holds_the_file local
      in
      if park then
        Eio.Cancel.protect @@ fun () ->
        match Eio_unix.Fd.remove fd with
        | None -> ()
        | Some unix_fd ->
            let closes_now =
              Stdlib.Mutex.protect tables_mutex @@ fun () ->
              if holds_the_file local then begin
                local.parked <- unix_fd :: local.parked;
                false
              end
              else true
            in
            if closes_now then Unix.close unix_fd)

(* The holder's side: set once the mutex is taken, and cleared, with every
   parked descriptor closed, once the record lock is let go. *)
let start_holding local =
  Stdlib.Mutex.protect tables_mutex (fun () -> local.holding <- true)

let stop_holding local =
  let parked =
    Stdlib.Mutex.protect tables_mutex @@ fun () ->
    let parked = local.parked in
    local.holding <- false;
    local.parked <- [];
    local.file <- None;
    parked
  in
  List.iter (fun fd -> try Unix.close fd with Unix.Unix_error _ -> ()) parked

let set_held_file local file =
  Stdlib.Mutex.protect tables_mutex (fun () -> local.file <- file)

(* [fn file fd] over the holder's descriptor, kept open for the call, with
   [fd] its Unix descriptor when it has one; [otherwise ()] when no fiber
   holds the file with a descriptor open, or the holder let go of it. [fn]
   reads through [fd] when there is one ({!read_held_record}), since the
   holder may close [file] during the call. An ask from this process answered
   here opens nothing, so it leaves nothing parked with the holder, however
   long the holder holds. *)
let with_held_file local ~otherwise fn =
  let file =
    Stdlib.Mutex.protect tables_mutex @@ fun () ->
    if local.holding then local.file else None
  in
  match file with
  | None -> otherwise ()
  | Some file -> (
      match Eio_unix.Resource.fd_opt file with
      | None -> fn file None
      | Some fd ->
          Eio_unix.Fd.use fd ~if_closed:otherwise (fun unix ->
              fn file (Some unix)))

(* [Some (fn fd)] over the readers' descriptor while they hold the file,
   called under the table's mutex, which their last unlock takes to close it;
   [None] otherwise. *)
let with_readers_fd local fn =
  Stdlib.Mutex.protect tables_mutex @@ fun () ->
  match local.record_readers with
  | Reading { fd = Some fd; _ } -> Some (fn fd)
  | Idle | Asking | Waiting _ | Reading { fd = None; _ } -> None

let read_readers_record fd =
  try pread_head fd record_bound with Unix.Unix_error _ -> ""

(* A fiber of this process holds the file: its record is read through the
   holder's descriptor. *)
let refused_by_a_fiber ~name local =
  let record =
    match with_readers_fd local read_readers_record with
    | Some record -> record
    | None -> with_held_file local ~otherwise:(fun () -> "") read_held_record
  in
  Lock_unavailable { path = name; holder = held_by_a_fiber (); record }

(* One budget covers both halves of the exclusion, so it is a moment both watch
   for rather than a duration each is handed. A daemon of the switch sleeps it
   on the scheduler's monotonic clock, from the first wait: an acquisition that
   never waits starts no timer. *)
type patience =
  | Wait  (** wait for the holder, however long it holds *)
  | Refuse  (** answer at once *)
  | Until of unit Eio.Promise.t Lazy.t  (** wait until the budget lapses *)

let budget ~sw seconds =
  Until
    (lazy
      (let lapsed, set_lapsed = Eio.Promise.create () in
       Eio.Fiber.fork_daemon ~sw (fun () ->
           Eio_unix.sleep seconds;
           Eio.Promise.resolve set_lapsed ();
           `Stop_daemon);
       lapsed))

(* [on_taken] runs the moment the mutex is held, so a caller records how to
   give it back before anything else can raise. A wait behind a holder, bounded
   or not, calls [on_wait ()] first. *)
let take_available ?(on_wait = ignore) ~patience ~refused ~on_taken ~try_take
    ~wait () =
  match patience with
  | Wait ->
      if not (try_take ()) then begin
        on_wait ();
        wait ()
      end;
      on_taken ()
  | Refuse -> if try_take () then on_taken () else raise (refused ())
  | Until _ when try_take () -> on_taken ()
  | Until lapsed ->
      on_wait ();
      (* [Fiber.first] cancels the loser, and a fiber cancelled inside
         [Eio.Mutex.lock] may have been granted the mutex all the same: the
         unlocker's wake and the cancellation race for one atomic and either
         can win. So what was taken is remembered rather than read off which
         fiber came back, and a mutex granted as the bound lapsed is held --
         and given back by the caller -- rather than dropped with nobody left
         to unlock it. *)
      let taken = ref false in
      let granted =
        Eio.Fiber.first
          (fun () ->
            wait ();
            taken := true;
            true)
          (fun () ->
            Eio.Promise.await (Lazy.force lapsed);
            false)
      in
      if granted || !taken then on_taken () else raise (refused ())

let take_mutex ?on_wait ~patience ~refused ~on_taken mutex =
  take_available ?on_wait ~patience ~refused ~on_taken
    ~try_take:(fun () -> Eio.Mutex.try_lock mutex)
    ~wait:(fun () -> Eio.Mutex.lock mutex)
    ()

let unlock_local local =
  Eio.Mutex.unlock local.mutex;
  Eio.Condition.broadcast local.changed

(* Readers share the inode gate, which keeps out every writer of this
   process. A lease reader takes a kernel lock of its own; record readers
   share one ({!enter_readers}), the record lock being the process's. *)
let take_shared_local ~patience ~refused ~on_wait ~on_taken local =
  let try_take () =
    let acquired =
      Stdlib.Mutex.protect tables_mutex @@ fun () ->
      if local.readers > 0 || Eio.Mutex.try_lock local.mutex then begin
        local.readers <- local.readers + 1;
        true
      end
      else false
    in
    if acquired then Eio.Condition.broadcast local.changed;
    acquired
  in
  let wait () =
    Eio.Condition.loop_no_mutex local.changed (fun () ->
        if try_take () then Some () else None)
  in
  take_available ~on_wait ~patience ~refused ~try_take ~wait
    ~on_taken:(fun () ->
      let active = Atomic.make true in
      on_taken (fun () ->
          if Atomic.exchange active false then begin
            let last =
              Stdlib.Mutex.protect tables_mutex @@ fun () ->
              local.readers <- local.readers - 1;
              local.readers = 0
            in
            if last then unlock_local local
          end))
    ()

(* Entering is queued too, on a mutex keyed by the caller's name: the stat or
   the open that keys the file suspends, so without this the order fibers
   reach the file's mutex is the order those came back in. The gate is held
   only across that, since a name is not a file. *)
let in_entry_order name fn =
  use_shared_mutex entry_gates name @@ fun { mutex; _ } ->
  let entered = ref false in
  Fun.protect
    ~finally:(fun () -> if !entered then Eio.Mutex.unlock mutex)
    (fun () ->
      Eio.Mutex.lock mutex;
      entered := true;
      fn ())

let lockf fd command = retry_eintr (fun fd -> Unix.lockf fd command 0) fd

let os_unlock fd =
  Eio.Cancel.protect @@ fun () ->
  Eio_unix.Fd.use_exn "Eio_fs_unix.unlock" fd @@ fun fd ->
  Eio_unix.run_in_systhread ~label:"eio-fs-unlock" (fun () ->
      lockf fd Unix.F_ULOCK)

(* A kernel's blocking lock request, on a thread of its own ([start notify])
   that writes to the pipe [notify] once answered, so the fiber waits on the
   pipe and a cancel reaches it: the cancel withdraws the request and joins the
   thread ([finish wait true]) before the fiber goes, so nothing outlives the
   wait, and a lock granted in that instant is let go. *)
let await_lock_request ~start ~finish ~let_go =
  let answered, notify = Unix.pipe ~cloexec:true () in
  Fun.protect ~finally:(fun () ->
      Unix.close answered;
      Unix.close notify)
  @@ fun () ->
  let wait = start notify in
  match Eio_unix.await_readable answered with
  | () -> ignore (finish wait false : bool)
  | exception (Eio.Cancel.Cancelled _ as e) ->
      if finish wait true then let_go ();
      raise e

let await_record_lock ?(mode = `Exclusive) fd =
  await_lock_request ~finish:record_lock_wait_end
    ~start:(fun notify -> record_lock_wait_start fd notify (mode = `Shared))
    ~let_go:(fun () -> lockf fd Unix.F_ULOCK)

(* [on_taken] runs the moment the record lock is held, as {!take_mutex}'s
   does. A wait asks once without waiting, calls [on_wait] if the lock is
   held, then makes the kernel's blocking request; a bounded wait races that
   request against its lapse, which withdraws it. *)
let take_os_lock ?(mode = `Exclusive) ~patience ~refused ~on_taken ~on_wait fd =
  let acquired = ref false in
  let command =
    match mode with `Exclusive -> Unix.F_TLOCK | `Shared -> Unix.F_TRLOCK
  in
  let ask () =
    Eio.Cancel.protect (fun () ->
        Eio_unix.Fd.use_exn "Eio_fs_unix.lock" fd @@ fun fd ->
        match
          Eio_unix.run_in_systhread ~label:"eio-fs-lock" (fun () ->
              lockf fd command)
        with
        | () ->
            acquired := true;
            on_taken ()
        | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EACCES), _, _) -> ())
  in
  let wait ~lapsed ~granted =
    ask ();
    if (not !acquired) && not (lapsed ()) then begin
      on_wait ();
      Eio_unix.Fd.use_exn "Eio_fs_unix.lock" fd @@ fun fd ->
      if granted fd then begin
        acquired := true;
        on_taken ()
      end
    end
  in
  (match patience with
  | Wait ->
      wait
        ~lapsed:(fun () -> false)
        ~granted:(fun fd ->
          await_record_lock ~mode fd;
          true)
  | Refuse -> ask ()
  | Until lapse ->
      wait
        ~lapsed:(fun () -> Eio.Promise.is_resolved (Lazy.force lapse))
        ~granted:(fun fd ->
          Eio.Fiber.first
            (fun () ->
              await_record_lock ~mode fd;
              true)
            (fun () ->
              Eio.Promise.await (Lazy.force lapse);
              false)));
  if not !acquired then raise (refused ())

(* A planted link under the rendezvous name would send the record lock to
   whatever it names. Creating is an exclusive open (O_CREAT|O_EXCL refuses an
   existing name, a dangling link included), and the opened descriptor's device
   and inode are then weighed against the name's own. Weighing the name before
   the open is only an early refusal. *)

type Eio.Exn.Backend.t += Not_a_lock_file of string

let () =
  Eio.Exn.Backend.register_pp (fun f -> function
    | Not_a_lock_file path ->
        Fmt.pf f "Not_a_lock_file %S" path;
        true
    | _ -> false)

let not_a_lock_file name =
  raise (Eio.Fs.err (Eio.Fs.Permission_denied (Not_a_lock_file name)))

(* A backend with no native path is named as it prints itself. *)
let name_of path =
  match Eio.Path.native path with
  | Some native -> native
  | None -> Fmt.str "%a" Eio.Path.pp path

let is_regular : Eio.File.Stat.kind -> bool = function
  | `Regular_file -> true
  | _ -> false

(* An absent name is the ordinary first acquisition: [create] decides whether
   the open makes one, and the descriptor is weighed either way. *)
let named_kind path =
  match Eio.Path.stat ~follow:false path with
  | stat -> Some stat
  | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> None

let check_lock_name ~name path =
  match named_kind path with
  | None -> ()
  | Some stat -> if not (is_regular stat.kind) then not_a_lock_file name

(* The device and inode of the file the name holds, refusing a name that holds
   no regular file; [None] while it holds nothing. *)
let named_key ~name path =
  match named_kind path with
  | None -> None
  | Some stat ->
      if not (is_regular stat.kind) then not_a_lock_file name;
      Some (stat.dev, stat.ino)

(* The file opened is the regular file the name holds. *)
let check_same_file ~name ~(opened : Eio.File.Stat.t) (named : Eio.File.Stat.t)
    =
  if
    (not (is_regular opened.kind))
    || (not (is_regular named.kind))
    || Int64.compare opened.dev named.dev <> 0
    || Int64.compare opened.ino named.ino <> 0
  then not_a_lock_file name

let check_locked_file ~name ~opened path =
  match named_kind path with
  | None -> not_a_lock_file name
  | Some named -> check_same_file ~name ~opened named

let update_lock_contents file contents =
  ignore (Eio.File.seek file Optint.Int63.zero `Set : Optint.Int63.t);
  Eio.Flow.copy_string contents file;
  Eio.File.truncate file (Optint.Int63.of_int (String.length contents))

(* An absent rendezvous is created exclusively, so the kernel refuses the name
   a link holds rather than following it; an existing one is opened without
   creating and its identity settled by [check_locked_file]. *)
let open_lock_file ~sw ~name
    ~(create : [ `Never | `If_missing of Eio.File.Unix_perm.t ]) path =
  match create with
  | `Never -> Eio.Path.open_out ~sw ~create:`Never path
  | `If_missing perm -> (
      match Eio.Path.open_out ~sw ~create:(`Exclusive perm) path with
      | file -> file
      | exception Eio.Io (Eio.Fs.E (Eio.Fs.Already_exists _), _) -> (
          match Eio.Path.open_out ~sw ~create:`Never path with
          | file -> file
          | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) ->
              not_a_lock_file name))

let block_patience ~sw = function
  | `Yes -> (Wait, Wait)
  | `No -> (Refuse, Refuse)
  | `Fibers -> (Wait, Refuse)
  | `For seconds ->
      let until = budget ~sw seconds in
      (until, until)

(* An acquisition keeps how to give back each thing it took, the latest
   first. Letting go runs them in that order, and a refusal part-way gives
   back what was already taken. *)
let let_go steps =
  Eio.Cancel.protect @@ fun () ->
  let taken = !steps in
  steps := [];
  List.iter (fun give_back -> give_back ()) taken

(* The name was given to another file between its key and its open. *)
exception Renamed

(* The key of the file the name holds, read before anything is opened; a
   name that holds nothing yet is opened (or created) first and keyed by its
   descriptor, which is returned with it. *)
let key_of_name ~taken ~name path open_rendezvous =
  in_entry_order name @@ fun () ->
  match named_key ~name path with
  | Some key -> (key, None)
  | None ->
      let file, (opened : Eio.File.Stat.t) = open_rendezvous () in
      taken (fun () -> Eio.Resource.close file);
      ((opened.dev, opened.ino), Some (file, opened))

(* The rendezvous opened once the mutex is held, which must be the file
   [key] names: a name given to another file in between raises [Renamed]. *)
let open_keyed ~taken ~key open_rendezvous =
  let file, (opened : Eio.File.Stat.t) = open_rendezvous () in
  let opened_key = (opened.dev, opened.ino) in
  if opened_key <> key then (
    (* Another fiber of this process may hold the file now named. *)
    use_local_lock opened_key (fun other -> let_go_of other file);
    Eio.Resource.close file;
    raise_notrace Renamed);
  taken (fun () -> Eio.Resource.close file);
  (file, opened)

let kernel_requests = Atomic.make 0

module Flock = struct
  let rec acquire ~shared fd ~nonblocking =
    match
      flock_native fd (if shared then Shared else Exclusive) nonblocking
    with
    | () -> ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) ->
        acquire ~shared fd ~nonblocking

  let flock ~shared fd ~nonblocking =
    Eio_unix.run_in_systhread ~label:"eio-fs-lease-lock" (fun () ->
        acquire ~shared fd ~nonblocking)

  (* Its thread runs no OCaml, so a domain whose wait is cancelled ends. *)
  let await_release ~shared fd =
    Atomic.incr kernel_requests;
    await_lock_request ~finish:flock_wait_end
      ~start:(fun notify ->
        flock_wait_start fd notify (Hold (if shared then Shared else Exclusive)))
      ~let_go:(fun () -> flock_unlock_native fd)

  (* A descriptor on [local]'s file closed, or parked with the fiber that
     holds its record lock, as {!let_go_of} does. *)
  let close_or_park local fd =
    let closes_now =
      Stdlib.Mutex.protect tables_mutex @@ fun () ->
      if local.holding then begin
        local.parked <- fd :: local.parked;
        false
      end
      else true
    in
    if closes_now then Unix.close fd

  let start_look local fd =
    let look_fd = Unix.dup ~cloexec:true fd in
    match Unix.pipe ~cloexec:true () with
    | exception e ->
        Unix.close look_fd;
        raise e
    | answered, notify -> (
        match flock_wait_start look_fd notify Look with
        | wait ->
            Atomic.incr kernel_requests;
            let w =
              { look_fd; answered; notify; wait; waiters = 1; outcome = None }
            in
            local.look <- Some w;
            w
        | exception e ->
            List.iter Unix.close [ look_fd; answered; notify ];
            raise e)

  (* The unanswered request a look joins, or a new one: a request answered
     before this look's own try failed is no wait for a release after it. *)
  let join_look local fd =
    Stdlib.Mutex.protect tables_mutex @@ fun () ->
    match local.look with
    | Some w when w.outcome = None && not (flock_wait_answered w.wait) ->
        w.waiters <- w.waiters + 1;
        w
    | Some _ | None -> start_look local fd

  let forget_look local w =
    match local.look with
    | Some current when current == w -> local.look <- None
    | Some _ | None -> ()

  let close_look local w =
    Unix.close w.answered;
    Unix.close w.notify;
    close_or_park local w.look_fd

  (* A waiter the answer woke: the first joins the thread, under the table's
     mutex since the thread has answered, and every one reads its outcome. *)
  let answered_look local w =
    let outcome, last =
      Stdlib.Mutex.protect tables_mutex @@ fun () ->
      let outcome =
        match w.outcome with
        | Some outcome -> outcome
        | None ->
            let outcome =
              match flock_wait_end w.wait false with
              | _ -> Ok ()
              | exception e -> Error e
            in
            w.outcome <- Some outcome;
            forget_look local w;
            outcome
      in
      w.waiters <- w.waiters - 1;
      (outcome, w.waiters = 0)
    in
    if last then close_look local w;
    match outcome with Ok () -> () | Error e -> raise e

  (* A cancelled waiter: the last withdraws a request no waiter joined. *)
  let cancelled_look local w =
    let last, unjoined =
      Stdlib.Mutex.protect tables_mutex @@ fun () ->
      w.waiters <- w.waiters - 1;
      if w.waiters = 0 then forget_look local w;
      (w.waiters = 0, w.outcome = None)
    in
    if last then begin
      if unjoined && flock_wait_end w.wait true then
        flock_unlock_native w.look_fd;
      close_look local w
    end

  (* A look's wait, which the thread that asked lets go as it is granted. *)
  let await_look local fd =
    let w = join_look local fd in
    match Eio_unix.await_readable w.answered with
    | () -> answered_look local w
    | exception (Eio.Cancel.Cancelled _ as e) ->
        cancelled_look local w;
        raise e

  let await ?look ~shared fd =
    match look with
    | Some local -> await_look local fd
    | None -> await_release ~shared fd

  (* A [look] at [local]'s file holds nothing once answered: the lock it was
     granted is let go before it returns, without waiting, on the thread that
     asked, and the fibers of this process that wait for one file's release
     share one kernel request. *)
  let use_os_lock ?look ~shared ~patience ~refused ~on_wait fd fn =
    let acquired = ref false in
    let ask ~nonblocking =
      Eio.Cancel.protect @@ fun () ->
      match flock ~shared fd ~nonblocking with
      | () ->
          if Option.is_some look then flock_unlock_native fd;
          acquired := true
      | exception
          Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EACCES), _, _)
        ->
          ()
    in
    (match patience with
    | Wait ->
        ask ~nonblocking:true;
        if not !acquired then begin
          on_wait ();
          await ?look ~shared fd;
          acquired := true
        end
    | Refuse -> ask ~nonblocking:true
    | Until lapsed ->
        ask ~nonblocking:true;
        if (not !acquired) && not (Eio.Promise.is_resolved (Lazy.force lapsed))
        then begin
          on_wait ();
          acquired :=
            Eio.Fiber.first
              (fun () ->
                await ?look ~shared fd;
                true)
              (fun () ->
                Eio.Promise.await (Lazy.force lapsed);
                false)
        end);
    if not !acquired then raise (refused ());
    fn ()
end

(* The record lock on the rendezvous's descriptor. A rendezvous with none has
   no record lock to take, which only a process-local backend allows. *)
let take_record_lock ~taken ~patience ~on_wait ~name file path =
  match Eio_unix.Resource.fd_opt file with
  | Some fd ->
      (* Darwin's record locks already conflict with BSD flock; taking both
         on one descriptor would conflict with our own lock. Linux keeps the
         two families independent, so its record-lock owner takes both. *)
      if not (is_darwin ()) then
        Eio_unix.Fd.use_exn "Eio_fs_unix.with_lock" fd (fun raw_fd ->
            Flock.use_os_lock ~shared:false ~patience
              ~refused:(fun () ->
                refusal ~name ~holder:(held_by_a_process raw_fd) file)
              ~on_wait raw_fd
              (fun () ->
                taken (fun () ->
                    Eio_unix.Fd.use_exn "Eio_fs_unix.with_lock.unlock" fd
                      flock_unlock_native)));
      take_os_lock ~patience
        ~refused:(fun () ->
          let holder =
            Eio_unix.Fd.use_exn "Eio_fs_unix.with_lock" fd held_by_a_process
          in
          refusal ~name ~holder file)
        ~on_taken:(fun () -> taken (fun () -> os_unlock fd))
        ~on_wait fd
  | None ->
      if not (Eio_fs_sync.is_process_local (fst path)) then
        Fmt.invalid_arg
          "Eio_fs_unix.with_lock: %s: the rendezvous carries no Unix file \
           descriptor and its backend registers no Eio_fs_sync.Process_local"
          name

(* The mutex is keyed by the file the name holds, read before anything is
   opened, so an ask that waits for or is refused by a fiber of this process
   opens no descriptor to leave with the holder: POSIX drops the record lock
   on any close, so such a descriptor could only be parked until the hold
   ends. The rendezvous is opened once the mutex is held, on [sw], which
   closes it, and a name given to another file in between is keyed again. A
   name that holds nothing yet is opened (or created) first and keyed by its
   descriptor. A rendezvous with no descriptor has no record lock to take: a
   process-local backend makes the mutex the whole exclusion, and any other is
   refused. [block] is answered per half: the mutex is held by a fiber, the
   record lock by another process; its bound is kept on a switch of its own,
   which ends with the acquisition. *)
let take_inode_gate ~taken ~shared ~patience ~on_wait ~name ~opened_first local
    =
  let release_reader = ref ignore in
  let entered = ref false in
  Option.iter
    (fun (file, _) ->
      taken (fun () -> if not !entered then let_go_of local file))
    opened_first;
  let refused () =
    match opened_first with
    | Some (file, _) -> refusal ~name ~holder:(held_by_a_fiber ()) file
    | None -> refused_by_a_fiber ~name local
  in
  if shared then
    take_shared_local ~patience ~refused ~on_wait local
      ~on_taken:(fun release ->
        entered := true;
        release_reader := release;
        taken release)
  else begin
    take_mutex ~on_wait ~patience ~refused
      ~on_taken:(fun () ->
        entered := true;
        taken (fun () -> unlock_local local))
      local.mutex;
    start_holding local;
    taken (fun () -> stop_holding local)
  end;
  !release_reader

let take_lease_lock ?look ~shared ~patience ~on_wait ~name file =
  match Eio_unix.Resource.fd_opt file with
  | Some fd ->
      Eio_unix.Fd.use_exn "Eio_fs_unix.Lease.acquire" fd @@ fun raw_fd ->
      Flock.use_os_lock ?look ~shared ~patience
        ~refused:(fun () -> refusal ~name ~holder:None file)
        ~on_wait raw_fd ignore
  | None ->
      Fmt.invalid_arg
        "Eio_fs_unix.Lease: %s: the rendezvous carries no Unix file descriptor"
        name

(* ---- the readers of a file share its record read lock ----

   The record lock is the process's: an unlock through any descriptor, or a
   close of any, drops it for every reader of the file in this process. So the
   readers keep one lock, on a descriptor of their own, a duplicate of the
   first reader's: the reader that finds none takes it, a later one joins, and
   the last to leave lets it go. No descriptor on the file is closed from the
   first reader's ask to that unlock ({!holds_the_file}), and a joining reader
   opens none. *)

let set_readers local state =
  Stdlib.Mutex.protect tables_mutex (fun () -> local.record_readers <- state);
  Eio.Condition.broadcast local.changed

(* The descriptors parked while the readers held the file are closed before
   they are [Idle]: a close once another reader took the lock again would drop
   it. *)
let rec readers_idle local =
  let parked =
    Stdlib.Mutex.protect tables_mutex @@ fun () ->
    match local.parked with
    | [] ->
        local.record_readers <- Idle;
        []
    | parked ->
        local.parked <- [];
        parked
  in
  match parked with
  | [] -> Eio.Condition.broadcast local.changed
  | parked ->
      List.iter
        (fun fd -> try Unix.close fd with Unix.Unix_error _ -> ())
        parked;
      readers_idle local

let leave_readers local =
  Eio.Cancel.protect @@ fun () ->
  let last =
    Stdlib.Mutex.protect tables_mutex @@ fun () ->
    match local.record_readers with
    | Reading r ->
        r.count <- r.count - 1;
        if r.count = 0 then begin
          local.record_readers <- Asking;
          Some r.fd
        end
        else None
    | Idle | Asking | Waiting _ -> None
  in
  match last with
  | None -> ()
  | Some fd ->
      Fun.protect ~finally:(fun () -> readers_idle local) @@ fun () ->
      Option.iter
        (fun fd ->
          Fun.protect ~finally:(fun () ->
              try Unix.close fd with Unix.Unix_error _ -> ())
          @@ fun () ->
          Eio_unix.run_in_systhread ~label:"eio-fs-unlock" (fun () ->
              lockf fd Unix.F_ULOCK;
              if not (is_darwin ()) then flock_unlock_native fd))
        fd

(* Joins the readers holding the record lock, or is the one to take it
   ([`Lead], the readers then [Asking]). An ask in flight is waited for, since
   it answers at once; a reader waiting for another process is waited behind
   as [patience] says, and refused with what it found. *)
let rec enter_readers ~patience ~on_wait local =
  let seen, entry =
    Stdlib.Mutex.protect tables_mutex @@ fun () ->
    let seen = local.record_readers in
    match seen with
    | Reading r ->
        r.count <- r.count + 1;
        (seen, `Joined)
    | Idle ->
        local.record_readers <- Asking;
        (seen, `Lead)
    | Asking -> (seen, `Asked)
    | Waiting refusal -> (seen, `Behind refusal)
  in
  let changed () =
    Eio.Condition.loop_no_mutex local.changed (fun () ->
        if
          Stdlib.Mutex.protect tables_mutex (fun () ->
              local.record_readers != seen)
        then Some ()
        else None)
  in
  let again () = enter_readers ~patience ~on_wait:ignore local in
  match entry with
  | (`Joined | `Lead) as entry -> entry
  | `Asked ->
      changed ();
      enter_readers ~patience ~on_wait local
  | `Behind refusal -> (
      match patience with
      | Refuse -> raise (Lock_unavailable refusal)
      | Wait ->
          on_wait ();
          changed ();
          again ()
      | Until lapse ->
          let lapse = Lazy.force lapse in
          if Eio.Promise.is_resolved lapse then raise (Lock_unavailable refusal);
          on_wait ();
          if
            Eio.Fiber.first
              (fun () ->
                changed ();
                true)
              (fun () ->
                Eio.Promise.await lapse;
                false)
          then again ()
          else raise (Lock_unavailable refusal))

(* A first reader that did not get the lock parks its descriptor and leaves
   the readers [Idle], unless it got as far as [Reading], whose release then
   lets the lock go. *)
let abandon_lead local ~flocked file fd =
  Eio.Cancel.protect @@ fun () ->
  let reading =
    Stdlib.Mutex.protect tables_mutex @@ fun () ->
    match local.record_readers with
    | Reading _ -> true
    | Idle | Asking | Waiting _ -> false
  in
  if flocked && not reading then
    Eio_unix.Fd.use_exn "Eio_fs_unix.with_lock" fd flock_unlock_native;
  let_go_of local file;
  if not reading then readers_idle local

(* The first reader takes the record read lock on [file] for the readers, with
   a shared [flock] on Linux, as {!take_record_lock} does for a writer. A wait
   for another process is [Waiting], so that a reader behind it is answered
   with the refusal; a reader that does not get the lock parks [file] and
   leaves the readers [Idle]. *)
let lead_readers ~taken ~patience ~on_wait ~name local file path =
  let fd = Eio_unix.Resource.fd_opt file in
  match fd with
  | None ->
      if not (Eio_fs_sync.is_process_local (fst path)) then begin
        readers_idle local;
        Fmt.invalid_arg
          "Eio_fs_unix.with_lock: %s: the rendezvous carries no Unix file \
           descriptor and its backend registers no Eio_fs_sync.Process_local"
          name
      end;
      set_readers local (Reading { fd = None; count = 1 });
      taken (fun () -> leave_readers local)
  | Some fd -> (
      let refused raw =
        {
          path = name;
          holder = held_by_a_process raw;
          record = read_record file;
        }
      in
      let on_wait () =
        Eio_unix.Fd.use_exn "Eio_fs_unix.with_lock" fd (fun raw ->
            set_readers local (Waiting (refused raw)));
        on_wait ()
      in
      let flocked = ref false in
      match
        if not (is_darwin ()) then
          Eio_unix.Fd.use_exn "Eio_fs_unix.with_lock" fd (fun raw ->
              Flock.use_os_lock ~shared:true ~patience
                ~refused:(fun () -> Lock_unavailable (refused raw))
                ~on_wait raw
                (fun () -> flocked := true));
        take_os_lock ~mode:`Shared ~patience
          ~refused:(fun () ->
            Eio_unix.Fd.use_exn "Eio_fs_unix.with_lock" fd (fun raw ->
                Lock_unavailable (refused raw)))
          ~on_taken:(fun () ->
            let group =
              Eio_unix.Fd.use_exn "Eio_fs_unix.with_lock" fd (fun raw ->
                  Unix.dup ~cloexec:true raw)
            in
            set_readers local (Reading { fd = Some group; count = 1 });
            taken (fun () -> leave_readers local))
          ~on_wait fd
      with
      | () -> taken (fun () -> let_go_of local file)
      | exception e ->
          let bt = Printexc.get_raw_backtrace () in
          abandon_lead local ~flocked:!flocked file fd;
          Printexc.raise_with_backtrace e bt)

(* A reader's record lock: joined, or taken by the first reader, who opens the
   rendezvous; a joining reader opens nothing, and gives back to the readers a
   descriptor it opened to key the file. *)
let take_readers_lock ~taken ~patience ~on_wait ~name ~opened_first ~key local
    open_rendezvous path =
  match enter_readers ~patience ~on_wait local with
  | `Joined ->
      taken (fun () -> leave_readers local);
      Option.iter
        (fun (file, _) -> taken (fun () -> let_go_of local file))
        opened_first;
      if named_key ~name path <> Some key then raise_notrace Renamed;
      None
  | `Lead ->
      let file, (opened : Eio.File.Stat.t) =
        match
          match opened_first with
          | Some opened -> opened
          | None -> open_keyed ~taken ~key open_rendezvous
        with
        | opened -> opened
        | exception e ->
            readers_idle local;
            raise e
      in
      lead_readers ~taken ~patience ~on_wait ~name local file path;
      check_locked_file ~name ~opened path;
      Some file

(* A writer's record lock, or a lease, on the rendezvous it opens. *)
let take_file_lock ~taken ~on_locked ?lease ~shared ~patience ~on_wait ~name
    ~opened_first ~key local open_rendezvous path =
  let file, (opened : Eio.File.Stat.t) =
    match opened_first with
    | Some opened -> opened
    | None -> open_keyed ~taken ~key open_rendezvous
  in
  if not shared then begin
    set_held_file local (Some (file :> Eio.File.ro_ty Eio.Resource.t));
    taken (fun () -> set_held_file local None)
  end;
  (* An explicitly unlocked reader may finish while another fiber holds a
     record lock. Closing its descriptor must not drop that writer's lock. *)
  taken (fun () -> let_go_of local file);
  (match lease with
  | None -> take_record_lock ~taken ~patience ~on_wait ~name file path
  | Some lease ->
      take_lease_lock
        ?look:(if lease = `Look then Some local else None)
        ~shared ~patience ~on_wait ~name file);
  check_locked_file ~name ~opened path;
  on_locked file;
  file

let rec acquire_file ~sw ~open_file ~on_locked ?lease ?(mode = `Exclusive)
    ?(block : [ `Yes | `No | `Fibers | `For of float ] = `Yes) ?patience
    ?(on_wait = ignore) path =
  let name = name_of path in
  let steps = ref [] in
  let taken give_back = steps := give_back :: !steps in
  let shared =
    match (lease, mode) with
    | Some (`Shared | `Look), _ | None, `Shared -> true
    | Some `Exclusive, _ | None, `Exclusive -> false
  in
  let open_rendezvous () =
    let file = open_file ~sw ~name path in
    (file, (Eio.File.stat file : Eio.File.Stat.t))
  in
  match
    Eio.Switch.run @@ fun budget_sw ->
    let fibers, processes =
      match patience with
      | Some patience -> patience
      | None -> block_patience ~sw:budget_sw block
    in
    let key, opened_first = key_of_name ~taken ~name path open_rendezvous in
    let local = shared_mutex local_locks key in
    taken (fun () -> done_with_shared_mutex local_locks key local);
    let release_reader =
      take_inode_gate ~taken ~shared ~patience:fibers ~on_wait ~name
        ~opened_first local
    in
    let file =
      match (lease, mode) with
      | None, `Shared ->
          take_readers_lock ~taken ~patience:processes ~on_wait ~name
            ~opened_first ~key local open_rendezvous path
      | _ ->
          Some
            (take_file_lock ~taken ~on_locked ?lease ~shared ~patience:processes
               ~on_wait ~name ~opened_first ~key local open_rendezvous path)
    in
    (file, key, release_reader)
  with
  | file, key, release_reader ->
      (file, key, (fun () -> let_go steps), release_reader)
  | exception Renamed ->
      let_go steps;
      acquire_file ~sw ~open_file ~on_locked ?lease ~mode ~block ?patience
        ~on_wait path
  | exception e ->
      let bt = Printexc.get_raw_backtrace () in
      let_go steps;
      Printexc.raise_with_backtrace e bt

let acquire ~sw ?lease ?mode ?block ?patience ?(create = `If_missing 0o600)
    ?contents ?(stamp = Fun.id) ?on_wait path =
  if mode = Some `Shared && Option.is_some contents then
    Fmt.invalid_arg "Eio_fs_unix: %s: a shared lock writes no contents"
      (name_of path);
  let on_locked file =
    Option.iter
      (fun contents -> update_lock_contents file (stamp contents))
      contents
  in
  acquire_file ~sw ~open_file:(open_lock_file ~create) ~on_locked ?lease ?mode
    ?block ?patience ?on_wait path

let with_lock ?mode ?block ?create ?contents ?on_wait path fn =
  Eio.Switch.run @@ fun sw ->
  let _, _, let_go, _ =
    acquire ~sw ?mode ?block ?create ?contents ?on_wait path
  in
  Fun.protect ~finally:let_go fn

(* A held lock is an acquisition whose giving back waits for {!Held.release}
   or for [sw]'s release hooks, which run after every fiber of [sw] has
   finished: a hook the holder registered after taking it runs first, while
   the lock is still held. Every write through the file is serialised. *)
module Held = struct
  type id = { dev : int64; ino : int64 }

  type t = {
    name : string;
    id : id;
    mode : [ `Shared | `Exclusive ];
    mutable file : Eio.File.rw_ty Eio.Resource.t option;
    mutable held : bool;
    let_go : unit -> unit;
    writing : Eio.Mutex.t;
  }

  let id t = t.id

  let exclusive what t =
    if t.mode = `Shared then
      Fmt.invalid_arg "Eio_fs_unix.Held.%s: %s is held shared" what t.name

  (* A refused restate is the caller's mistake and poisons nothing. *)
  let writing t fn =
    Eio.Cancel.protect @@ fun () ->
    Eio.Mutex.lock t.writing;
    Fun.protect ~finally:(fun () -> Eio.Mutex.unlock t.writing) fn

  let release ?contents t =
    if Option.is_some contents then exclusive "release" t;
    writing t @@ fun () ->
    if t.held then begin
      t.held <- false;
      let file = t.file in
      t.file <- None;
      Fun.protect ~finally:t.let_go (fun () ->
          match (file, contents) with
          | Some file, Some contents -> update_lock_contents file contents
          | _ -> ())
    end

  let take ~sw ?(mode = `Exclusive) ?block ?create ?contents ?on_wait path =
    let file, (dev, ino), let_go, _ =
      acquire ~sw ~mode ?block ?create ?contents ?on_wait path
    in
    let t =
      {
        name = name_of path;
        id = { dev; ino };
        mode;
        file = Option.map (fun f -> (f :> Eio.File.rw_ty Eio.Resource.t)) file;
        held = true;
        let_go;
        writing = Eio.Mutex.create ();
      }
    in
    Eio.Switch.on_release sw (fun () -> release t);
    t

  (* Taking the record lock again on the held descriptor changes nothing while
     it is held, and restores it after a close elsewhere in this process
     dropped it; a process that took it in between is named, and nothing is
     written. *)
  let take_back t file =
    match Eio_unix.Resource.fd_opt file with
    | None -> ()
    | Some fd ->
        take_os_lock ~patience:Refuse
          ~refused:(fun () ->
            let holder =
              Eio_unix.Fd.use_exn "Eio_fs_unix.Held.restate" fd
                held_by_a_process
            in
            refusal ~name:t.name ~holder file)
          ~on_taken:ignore ~on_wait:ignore fd

  let restate t contents =
    exclusive "restate" t;
    writing t @@ fun () ->
    match t.file with
    | Some file when t.held ->
        take_back t file;
        update_lock_contents file contents
    | _ -> invalid_arg "Eio_fs_unix.Held.restate: the lock has been released"
end

let hold ~sw ?mode ?block ?create ?contents ?on_wait path =
  let (_ : Held.t) =
    Held.take ~sw ?mode ?block ?create ?contents ?on_wait path
  in
  ()

(* The kernel is asked first: it names another process holding the record
   lock, and a fiber of this process waiting for that process holds the mutex
   and not the lock. A fiber holder is this process, which the kernel never
   reports. While a fiber holds the file, both are asked through the holder's
   descriptor, so the probe opens none of its own. *)
(* The lock over the open lock [file], whose stat is [opened]. *)
let probe_file ~name file (opened : Eio.File.Stat.t) =
  use_local_lock (opened.dev, opened.ino) @@ fun local ->
  Fun.protect ~finally:(fun () -> let_go_of local file) @@ fun () ->
  let another =
    match Eio_unix.Resource.fd_opt file with
    | None -> None
    | Some fd -> Eio_unix.Fd.use_exn "Eio_fs_unix.probe" fd held_by_a_process
  in
  let holder =
    match another with
    | Some _ -> another
    | None ->
        if
          Stdlib.Mutex.protect tables_mutex (fun () ->
              local.holding
              ||
              match local.record_readers with
              | Reading _ -> true
              | Idle | Asking | Waiting _ -> false)
        then held_by_a_fiber ()
        else None
  in
  let record = read_record file in
  match holder with
  | None -> `Free record
  | Some _ -> `Held { path = name; holder; record }

(* The probe of the file the name holds once opened. A lock file that went
   after the open, as a ticket its holder removes, is absent, as it would be
   had it gone before; a name given to another regular file meanwhile, as a
   ticket's number given to the next ticket, is [`Renamed], for the caller
   to probe the file it holds now. *)
let probe_opened ~name path =
  Eio.Switch.run @@ fun sw ->
  check_lock_name ~name path;
  let file = Eio.Path.open_in ~sw path in
  let opened = Eio.File.stat file in
  match named_kind path with
  | None ->
      raise
        (Eio.Fs.err
           (Eio.Fs.Not_found (Eio_unix.Unix_error (Unix.ENOENT, "stat", name))))
  | Some named
    when is_regular opened.kind && is_regular named.kind
         && (Int64.compare opened.dev named.dev <> 0
            || Int64.compare opened.ino named.ino <> 0) ->
      `Renamed
  | Some named ->
      check_same_file ~name ~opened named;
      `Answer (probe_file ~name file opened)

(* The probes a name given to new files over and over may take before it is
   refused: each needs the name to be given to another file while the probe
   reads it. *)
let probe_attempts = 8

let rec probe_at ~attempts path =
  let name = name_of path in
  let from_the_holder =
    match named_key ~name path with
    | None -> None
    | Some key -> (
        match
          Stdlib.Mutex.protect tables_mutex (fun () ->
              Hashtbl.find_opt local_locks key)
        with
        | None -> None
        | Some local -> (
            let from_the_readers fd =
              let holder =
                match held_by_a_process fd with
                | Some _ as another -> another
                | None -> held_by_a_fiber ()
              in
              `Held { path = name; holder; record = read_readers_record fd }
            in
            match with_readers_fd local from_the_readers with
            | Some _ as answer -> answer
            | None ->
                with_held_file local
                  ~otherwise:(fun () -> None)
                  (fun file fd ->
                    let holder =
                      match Option.bind fd held_by_a_process with
                      | Some _ as another -> another
                      | None -> held_by_a_fiber ()
                    in
                    Some
                      (`Held
                         {
                           path = name;
                           holder;
                           record = read_held_record file fd;
                         }))))
  in
  match from_the_holder with
  | Some answer -> answer
  | None -> (
      match probe_opened ~name path with
      | `Answer answer -> answer
      | `Renamed when attempts > 1 -> probe_at ~attempts:(attempts - 1) path
      | `Renamed -> not_a_lock_file name)

let probe path = probe_at ~attempts:probe_attempts path

module Lease = struct
  type t = {
    fd : Eio_unix.Fd.t;
    release_reader : unit -> unit;
    let_go : unit -> unit;
  }

  type block = [ `Yes | `No | `Fibers | `For of float ]

  let fd t = t.fd

  let unlock t =
    Eio.Cancel.protect @@ fun () ->
    Eio_unix.Fd.use_exn "Eio_fs_unix.Lease.unlock" t.fd flock_unlock_native;
    t.release_reader ()

  let release t = t.let_go ()
  let kernel_requests () = Atomic.get kernel_requests

  let taken ~sw ~lease ?patience ?block ?create ?contents ?stamp ?on_wait path =
    let file, let_go, release_reader =
      match (lease, create) with
      | (`Shared | `Look), Some `Never ->
          (* Opened through the wrapper, which sees the open as it sees any,
             its faults and a power cut included, and again beneath every
             wrapper ({!base_dir}), where the lease, a flock(2) on the
             descriptor, is taken on the base's file. *)
          let open_file ~sw ~name:_ ((dir, name) as path) =
            let dir = (dir :> Eio.Fs.dir_ty Eio.Resource.t) in
            match base_dir dir with
            | base when base == dir -> Eio.Path.open_in ~sw path
            | base ->
                Eio.Switch.run (fun sw ->
                    Eio.Resource.close (Eio.Path.open_in ~sw path));
                Eio.Path.open_in ~sw (base, name)
          in
          let file, _, let_go, release_reader =
            acquire_file ~sw ~open_file ~on_locked:ignore ~lease ?patience
              ?block ?on_wait path
          in
          (file, let_go, release_reader)
      | _ ->
          let file, _, let_go, release_reader =
            acquire ~sw ~lease ?patience ?block ?create ?contents ?stamp
              ?on_wait path
          in
          ( Option.map (fun f -> (f :> Eio.File.ro_ty Eio.Resource.t)) file,
            let_go,
            release_reader )
    in
    match Option.bind file Eio_unix.Resource.fd_opt with
    | Some fd ->
        let t = { fd; release_reader; let_go } in
        Eio.Switch.on_release sw (fun () -> release t);
        t
    | None ->
        let_go ();
        invalid_arg "Eio_fs_unix.Lease: acquired descriptor is unavailable"

  (* The refusal an exclusive holder of [path] gives: a shared lease tried
     without waiting and let go at once is granted beside shared holders, and
     refused by an exclusive one. [None] when only shared holders hold it,
     none does or it is absent. *)
  let exclusive_refusal path =
    match
      Eio.Switch.run @@ fun sw ->
      release (taken ~sw ~lease:`Shared ~block:`No ~create:`Never path)
    with
    | () -> None
    | exception (Lock_unavailable _ as refused) -> Some refused
    | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> None

  (* A gate is taken as any exclusive lease is, and taken again when the file
     it locked is no longer the one its name holds: a remover of the lease
     unlinks the gate it holds, and a take that waited on it takes the file
     its name holds now. Each take again needs another process to have
     unlinked or replaced the gate between this one's open and its lock, so
     the takes are bounded by the replacements others make. *)
  let rec take_gate ~sw ~patience ~on_wait ~create ~contents gate =
    match
      taken ~sw ~lease:`Exclusive ~patience ~on_wait ~create ~contents gate
    with
    | t -> t
    | exception
        (Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied (Not_a_lock_file _)), _) as
         e) -> (
        match Eio.Path.kind ~follow:false gate with
        | `Not_found | `Regular_file ->
            take_gate ~sw ~patience ~on_wait ~create ~contents gate
        | _ -> raise e)

  let once f =
    let called = ref false in
    fun () ->
      if not !called then begin
        called := true;
        f ()
      end

  let remove_file p =
    try Eio.Path.unlink p with Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> ()

  (* The exclusive lease on [path] taken holding [gate], which every
     exclusive take of [path] holds, so none is made between this take's look
     at the holders and its blocking take: with [`Readers], the gate tried
     without waiting, the wait is for the shared holders alone. One budget
     covers both waits, and [on_wait] is called once. The gate is let go
     after the lease. *)
  let gated ~sw ~gate ~block ?create ?contents ?stamp ?on_wait path =
    let on_wait = once (Option.value on_wait ~default:ignore) in
    Eio.Switch.run @@ fun budget_sw ->
    let wait = match block with `Readers -> `No | #block as b -> b in
    let patience = block_patience ~sw:budget_sw wait in
    let gate_create =
      match create with
      | Some (`If_missing _ as c) -> c
      | Some `Never | None -> `If_missing 0o600
    in
    let held =
      match
        take_gate ~sw ~patience ~on_wait ~create:gate_create
          ~contents:(Option.value contents ~default:"")
          gate
      with
      | held -> held
      | exception (Lock_unavailable _ as refused) ->
          raise (Option.value (exclusive_refusal path) ~default:refused)
    in
    let lease () =
      match block with
      | `Readers -> (
          match
            taken ~sw ~lease:`Exclusive ~block:`No ?create ?contents ?stamp path
          with
          | t -> t
          | exception (Lock_unavailable _ as refused) -> (
              match exclusive_refusal path with
              | None ->
                  taken ~sw ~lease:`Exclusive ~block:`Yes ?create ?contents
                    ?stamp ~on_wait path
              | Some _ -> raise refused))
      | #block ->
          taken ~sw ~lease:`Exclusive ~patience ?create ?contents ?stamp
            ~on_wait path
    in
    match lease () with
    | t ->
        {
          t with
          let_go =
            (fun () ->
              t.let_go ();
              release held);
        }
    | exception (Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) as e) ->
        (* An absent lease keeps no gate. *)
        let bt = Printexc.get_raw_backtrace () in
        remove_file gate;
        release held;
        Printexc.raise_with_backtrace e bt
    | exception e ->
        let bt = Printexc.get_raw_backtrace () in
        release held;
        Printexc.raise_with_backtrace e bt

  let take ~sw ?gate ?block ?create ?contents ?stamp ?on_wait path =
    match (gate, block) with
    | Some gate, _ ->
        gated ~sw ~gate
          ~block:(Option.value block ~default:`Yes)
          ?create ?contents ?stamp ?on_wait path
    | None, Some `Readers ->
        invalid_arg "Eio_fs_unix.Lease: a take with block `Readers needs a gate"
    | None, Some (#block as block) ->
        taken ~sw ~lease:`Exclusive ~block ?create ?contents ?stamp ?on_wait
          path
    | None, None ->
        taken ~sw ~lease:`Exclusive ?create ?contents ?stamp ?on_wait path

  let with_exclusive ?gate ?block ?create ?contents ?on_wait path fn =
    Eio.Switch.run @@ fun sw ->
    let t = take ~sw ?gate ?block ?create ?contents ?on_wait path in
    Fun.protect ~finally:(fun () -> release t) (fun () -> fn t)

  let with_shared ?block ?create ?on_wait path fn =
    Eio.Switch.run @@ fun sw ->
    let t = taken ~sw ~lease:`Shared ?block ?create ?on_wait path in
    Fun.protect ~finally:(fun () -> release t) (fun () -> fn t)

  let await_free ?on_wait path =
    match
      Eio.Switch.run @@ fun sw ->
      release (taken ~sw ~lease:`Look ~block:`Yes ~create:`Never ?on_wait path)
    with
    | () -> ()
    | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> ()
end

(* A backend-free component takes its critical section as an
   [Eio_fs_sync.Lock.t]; this is that section over a rendezvous of this
   filesystem's. Everything [with_lock] raises before the body begins becomes
   [Eio_fs_sync.Lock.Unavailable]; what the body raises travels out untouched. *)
module Rendezvous = struct
  (* The rendezvous is captured in the closure, keeping the section
     polymorphic in its result. *)
  type t = { enter : 'a. (unit -> 'a) -> 'a }

  let use t f = t.enter f
end

module Section = Eio_fs_sync.Lock.Make (Rendezvous)

let fail_unavailable fmt =
  Fmt.kstr (fun m -> raise (Eio_fs_sync.Lock.Unavailable m)) fmt

let enter_lock ?block ?create ?contents path f =
  let began = ref false in
  let section () =
    began := true;
    f ()
  in
  match with_lock ?block ?create ?contents path section with
  | answer -> answer
  | exception Lock_unavailable refusal when not !began ->
      fail_unavailable "%a" pp_refusal refusal
  | exception
      Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied (Not_a_lock_file name)), _)
    when not !began ->
      fail_unavailable "%s is not the lock's own regular file" name
  | exception (Eio.Io _ as e) when not !began ->
      fail_unavailable "%s cannot be locked: %s" (name_of path)
        (Printexc.to_string e)
  | exception Unix.Unix_error (e, _, _) when not !began ->
      fail_unavailable "%s cannot be locked: %s" (name_of path)
        (Unix.error_message e)
  | exception Invalid_argument m when not !began -> fail_unavailable "%s" m

let section ?block ?create ?contents path =
  Section.v
    { Rendezvous.enter = (fun f -> enter_lock ?block ?create ?contents path f) }
