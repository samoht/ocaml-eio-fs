(** Advisory locks and leases over a rendezvous file. {!Eio_fs_unix} includes
    this module. *)

type refusal = {
  path : string;  (** The native path of the lock file. *)
  holder : int option;
      (** The process holding the lock when it was refused: this process when a
          fiber of it holds it, otherwise the process the kernel reports holding
          the record lock ([fcntl F_GETLK]). [None] when the holder let go
          before it could be asked, and for a {!Lease}, whose [flock] the kernel
          names no holder of. *)
  record : string;
      (** The lock file's first 4096 bytes when the lock was refused: what the
          holder wrote through [contents], or [""]. It is read without the lock,
          so it is a diagnostic; {!field-holder} is the answer. *)
}
(** The type for a refused lock: which file, and who holds it. *)

exception Lock_unavailable of refusal
(** Raised by {!with_lock} when the lock is held and [block] says not to wait
    for the holder. It prints as {!pp_refusal} does. *)

val pp_refusal : refusal Fmt.t
(** [pp_refusal] formats a refusal as ["<path> is held by process <pid>"] for
    another process, ["<path> is held by another fiber of this process: <line>"]
    for a fiber of this one, [<line>] the first line its record carries, or
    ["<path> is held"] when its holder is [None]. *)

type Eio.Exn.Backend.t +=
  | Not_a_lock_file of string
        (** Why {!with_lock} refused a lock path: the name is not the lock's own
            regular file. *)

val with_lock :
  ?mode:[ `Shared | `Exclusive ] ->
  ?block:[ `Yes | `No | `Fibers | `For of float ] ->
  ?create:[ `Never | `If_missing of Eio.File.Unix_perm.t ] ->
  ?contents:string ->
  ?on_wait:(unit -> unit) ->
  _ Eio.Path.t ->
  (unit -> 'a) ->
  'a
(** [with_lock path fn] opens (or creates) [path], takes an advisory lock, and
    runs [fn ()] while holding it. Waiting for the operating-system lock
    suspends only the calling fiber. The lock is released when [fn] returns or
    raises.

    [mode] is [`Exclusive] by default: one holder at a time. A [`Shared] lock
    keeps out exclusive holders only, so shared holders are granted together;
    between processes it is the POSIX record read lock, and on Linux a shared
    [flock] too. The record lock belongs to the process, so the shared holders
    of one file in this process keep one lock, on a descriptor of their own,
    which the last of them lets go; a holder that joins them opens nothing. A
    shared lock writes no [contents].

    [create] controls whether an absent rendezvous is created; the default,
    [`If_missing 0o600], creates it owner-only, and [`Never] raises
    {!Eio.Fs.Not_found} when it is absent. [contents], when present, replaces
    the lock file's contents through the locked handle. [block] says what a hold
    another caller already has does: [`Yes] waits, [`No] raises
    {!Lock_unavailable}, [`Fibers] waits only for a fiber of this process, and
    [`For seconds] waits up to a monotonic bound. Locks are coordinated between
    fibers by device and inode, and between processes by the POSIX record lock.
    It also excludes {!Lease} readers and writers. On Linux, where BSD [flock]
    and POSIX record locks are independent, it takes an exclusive [flock] too;
    on Darwin the record lock already conflicts with leases.

    With [`Yes] or [`For seconds], a POSIX record lock another process holds is
    waited for by the kernel's blocking request ([fcntl] [F_SETLKW]), which
    answers when that process lets go: the lock is asked for once without
    waiting, [on_wait ()] is called once if it is held (it does nothing by
    default), and the request follows. A cancelled wait withdraws the request
    and answers at the cancel, and [`For seconds] withdraws it at its bound.
    With [`Yes], [`Fibers] or [`For seconds], a lock a fiber of this process
    holds is waited for in this process, and [on_wait ()] is called before that
    wait too. A wait for a BSD lease on Linux uses the cancellable wait of
    {!Lease.with_exclusive}; the outstanding kernel request ends once granted,
    with its private descriptor closed without entering [fn].

    [path] must be the lock's own regular file: a link, a directory, a FIFO, or
    a name that took the entry between resolution and open is refused with
    {!Eio.Fs.Permission_denied} carrying {!Not_a_lock_file}. A backend with no
    Unix descriptor is refused unless it registers {!Eio_fs_sync.Process_local}.

    @raise Lock_unavailable as described above.
    @raise Eio.Io
      with {!Eio.Fs.Not_found} when the rendezvous cannot be opened where it is
      named.
    @raise Eio.Io
      with {!Eio.Fs.Permission_denied} carrying {!Not_a_lock_file} when [path]
      is not the lock's own regular file.
    @raise Invalid_argument
      if the opened rendezvous carries no Unix descriptor and its backend is not
      {!Eio_fs_sync.Process_local}, or if [mode] is [`Shared] and [contents] is
      given.
    @raise Unix.Unix_error as [lockf]. *)

val hold :
  sw:Eio.Switch.t ->
  ?mode:[ `Shared | `Exclusive ] ->
  ?block:[ `Yes | `No | `Fibers | `For of float ] ->
  ?create:[ `Never | `If_missing of Eio.File.Unix_perm.t ] ->
  ?contents:string ->
  ?on_wait:(unit -> unit) ->
  _ Eio.Path.t ->
  unit
(** [hold ~sw path] is {!with_lock} over [path] for the rest of [sw]'s life: it
    returns once the lock is taken, and the lock is released when [sw] finishes.
    [mode], [block], [create], [contents] and [on_wait] are as {!with_lock}'s.

    @raise Lock_unavailable as {!with_lock} does.
    @raise Eio.Io as {!with_lock} does. *)

val probe : _ Eio.Path.t -> [ `Free of string | `Held of refusal ]
(** [probe path] is the lock over [path] as an acquisition would find it now,
    taken without acquiring it: [`Held r] names its holder as a refusal does,
    and [`Free record] carries the lock file's first 4096 bytes, what its last
    holder left there. The file is opened for reading only, and a descriptor on
    a lock this process holds is never closed while it is held, so a probe from
    the holding process keeps the hold.

    [path] must be the lock's own regular file, as {!with_lock}'s must. A name
    given to another regular file while the probe reads it is probed again, for
    the file it holds then.

    @raise Eio.Io
      with {!Eio.Fs.Not_found} when [path] is absent, or goes while the probe
      reads it.
    @raise Eio.Io
      with {!Eio.Fs.Permission_denied} carrying {!Not_a_lock_file} when [path]
      is not the lock's own regular file. *)

(** A lock held for as long as its holder says, restated as it goes. *)
module Held : sig
  type t
  (** The type for a lock this process holds. *)

  val take :
    sw:Eio.Switch.t ->
    ?mode:[ `Shared | `Exclusive ] ->
    ?block:[ `Yes | `No | `Fibers | `For of float ] ->
    ?create:[ `Never | `If_missing of Eio.File.Unix_perm.t ] ->
    ?contents:string ->
    ?on_wait:(unit -> unit) ->
    _ Eio.Path.t ->
    t
  (** [take ~sw path] is {!with_lock} over [path], held from when it returns
      until {!release} or the end of [sw], whichever comes first. [mode],
      [block], [create], [contents] and [on_wait] are as {!with_lock}'s.

      @raise Lock_unavailable as {!with_lock} does.
      @raise Eio.Io as {!with_lock} does.
      @raise Invalid_argument as {!with_lock} does. *)

  type id = { dev : int64; ino : int64 }
  (** The type for the identity of a file: its device and inode. *)

  val id : t -> id
  (** [id h] is the file [h] holds: the device and inode of the descriptor the
      lock was taken through, whatever the name reaches afterwards. *)

  val restate : t -> string -> unit
  (** [restate h contents] replaces the lock file's contents with [contents]
      through the held descriptor, so no reader finds the file unlocked between
      the writes and the hold is kept. It first takes the record lock again on
      that descriptor, which restores a hold a close of the file elsewhere in
      this process dropped.

      @raise Lock_unavailable
        when another process took the lock after such a close; nothing is
        written.
      @raise Invalid_argument if [h] has been released or is held shared. *)

  val release : ?contents:string -> t -> unit
  (** [release ~contents h] writes [contents], when present, through the held
      descriptor and lets the lock go, returning once it is free. Releasing a
      released lock, or one whose switch has ended, does nothing. A shared
      holder lets go of its share: the operating-system lock is let go by the
      last shared holder of the file in this process.

      @raise Invalid_argument
        if [contents] is given and [h] is held shared; nothing is released. *)
end

val await_record_lock :
  ?mode:[ `Shared | `Exclusive ] -> Unix.file_descr -> unit
(** [await_record_lock ~mode fd] takes the POSIX record lock over [fd], from its
    offset to the end of the file as [lockf] does, by the kernel's blocking
    request ([fcntl] [F_SETLKW]), and returns once the kernel grants it. [mode]
    is [`Exclusive] (a write lock) by default, or [`Shared] (a read lock). The
    request waits on a thread of its own and the calling fiber waits for its
    answer, so the domain goes on running other fibers; a cancel withdraws the
    request, and a lock granted in that instant is let go.

    It is the wait under {!with_lock}, for a caller that keeps its own
    descriptors: the record lock belongs to the process, and closing any
    descriptor on the file drops it.

    @raise Unix.Unix_error as [fcntl] does. *)

module Lease : sig
  type t

  val fd : t -> Eio_unix.Fd.t
  (** [fd lease] is the descriptor whose open file description owns the lease. A
      supervisor can inherit it before the callback returns. Closing the
      parent's descriptor does not release the lease while an inherited
      descriptor remains open. The descriptor must be closed, or the lease
      {!unlock}ed, to release it. *)

  val unlock : t -> unit
  (** [unlock lease] lets go of [lease] by the kernel's [flock] [LOCK_UN] on its
      open file description, so every descriptor sharing that description, one a
      supervisor inherited included, holds nothing from then on. The descriptors
      stay open. An exclusive callback still returns to let go of its
      process-local admission and its gate; a shared acquisition gives that
      admission back immediately. *)

  val take :
    sw:Eio.Switch.t ->
    ?gate:_ Eio.Path.t ->
    ?block:[ `Yes | `No | `Fibers | `For of float | `Readers ] ->
    ?create:[ `Never | `If_missing of Eio.File.Unix_perm.t ] ->
    ?contents:string ->
    ?stamp:(string -> string) ->
    ?on_wait:(unit -> unit) ->
    _ Eio.Path.t ->
    t
  (** [take ~sw path] acquires the exclusive lease described by
      {!with_exclusive}. Its descriptor, process-local admission and gate remain
      held until {!release} or [sw]'s release hooks run. Acquisition has the
      same cancellation and refusal behavior as {!with_exclusive}. [stamp]
      prepares [contents] once the lease is acquired, immediately before the
      write. It does not prepare the gate's record. *)

  val release : t -> unit
  (** [release lease] closes this holder's descriptor and gives back its
      process-local admission, then lets its gate go. Repeated calls do nothing.
      An inherited copy of the descriptor keeps its kernel lease until its last
      copy closes; use {!unlock} to release the shared open file description
      immediately. *)

  val with_exclusive :
    ?gate:_ Eio.Path.t ->
    ?block:[ `Yes | `No | `Fibers | `For of float | `Readers ] ->
    ?create:[ `Never | `If_missing of Eio.File.Unix_perm.t ] ->
    ?contents:string ->
    ?on_wait:(unit -> unit) ->
    _ Eio.Path.t ->
    (t -> 'a) ->
    'a
  (** [with_exclusive path fn] opens or creates [path], takes an exclusive BSD
      [flock], and calls [fn] with the descriptor that owns it. The lease is
      released when the last copy of that descriptor closes. The callback's
      descriptor is closed when the callback returns unless another process
      inherited it.

      [create] controls whether an absent rendezvous is created; the default,
      [`If_missing 0o600], creates it owner-only, and [`Never] raises
      {!Eio.Fs.Not_found} when absent. [contents], when present, replaces the
      rendezvous contents while the lease is held. [block] selects the wait
      policy used by {!with_lock}.

      [gate], when given, is a lease on a file of its own that every exclusive
      take of [path] passes: the take holds it exclusively before it takes
      [path], and for as long as this descriptor holds [path], until {!release},
      the callback's return or [sw]'s end, so no take of [path] is made between
      another's look at its holders and its take. A held gate is waited for or
      refused as [block] says of [path], and the refusal is that of [path]'s
      holder when an exclusive one holds it, else that of the take under way,
      whose [contents] (or nothing) the gate's file holds. The file is created
      when absent, with [create]'s permissions or [0o600]; its directory must
      exist. A take that finds [path] absent with [create] [`Never] removes the
      gate it holds. A caller that removes [path] holding it removes [gate]
      first, holding it too: a take that waited on a removed gate takes the file
      its name holds then.

      With [block] [`Readers], which needs a [gate], a lease only shared holders
      hold is waited for as with [`Yes], and one an exclusive holder holds is
      refused as with [`No]: a reader's look, a shared lease taken and let go at
      once, delays the take and never refuses it. The gate is tried without
      waiting, so another take under way refuses the take, and is held
      throughout its wait, which is for the shared holders alone.

      With [block] [`Yes] or [`For seconds], a lease another process holds is
      waited for by the kernel's blocking [flock], which answers when that
      process lets go: the lease is tried first, [on_wait ()] is called once if
      it is held (it does nothing by default), and the wait follows, which
      [`For seconds] answers at its bound if the holder has not let go by then.
      With [`Yes], [`Fibers] or [`For seconds], a lease a fiber of this process
      holds is waited for in this process, and [on_wait ()] is called before
      that wait too. A cancelled wait answers at the cancel. [flock] is no
      cancellation point, so its request stays with the kernel on a thread of
      its own, which lets the lease go once granted; the lease belongs to the
      open file description, which no other caller shares, so that grant takes
      nothing from anyone.

      Only a path backed by a native Unix descriptor can hold a lease. The path
      must name its own regular file; a link, directory, FIFO, or name changed
      between resolution and open is refused with {!Eio.Fs.Permission_denied}
      carrying {!Not_a_lock_file}.

      Unlike {!with_lock}, this operation does not unlock when [fn] returns.
      Closing the callback's descriptor releases the lock only when it was the
      last open descriptor referring to the same open file description.

      @raise Lock_unavailable when a hold is refused or exceeds its bound.
      @raise Eio.Io
        with {!Eio.Fs.Not_found} when the rendezvous is absent and [create] is
        [`Never].
      @raise Eio.Io
        with {!Eio.Fs.Permission_denied} carrying {!Not_a_lock_file} when the
        path or the gate is not its own regular file.
      @raise Invalid_argument
        when the filesystem provides no Unix descriptor, or [block] is
        [`Readers] and no [gate] is given.
      @raise Unix.Unix_error as [flock]. *)

  val with_shared :
    ?block:[ `Yes | `No | `Fibers | `For of float ] ->
    ?create:[ `Never | `If_missing of Eio.File.Unix_perm.t ] ->
    ?on_wait:(unit -> unit) ->
    _ Eio.Path.t ->
    (t -> 'a) ->
    'a
  (** [with_shared path fn] acquires a shared BSD [flock] on an independent open
      file description. Readers may overlap, including fibers of this process.
      An exclusive lease or {!with_lock} excludes these readers. The creation,
      wait, cancellation and path checks are those of {!with_exclusive}; readers
      take no gate and do not replace the rendezvous contents. With [`Never],
      read access to the existing rendezvous suffices.

      Returning closes the callback's descriptor without unlocking. An inherited
      descriptor keeps the hold until its last copy closes. {!unlock} releases
      this reader's hold and its process-local admission immediately, without
      releasing independently acquired readers. *)

  val await_free : ?on_wait:(unit -> unit) -> _ Eio.Path.t -> unit
  (** [await_free path] returns once no exclusive holder holds the lease on
      [path], or at once when [path] is absent. It holds nothing at any time its
      caller runs: a lease free now is looked at by a shared [flock] tried
      without waiting and let go at once, and a held one is waited for by the
      kernel's blocking shared request, which the thread that made it lets go as
      it is granted, before it answers. So an exclusive take waiting behind the
      holder is never held off by this wait, however long the waiting fiber's
      domain takes to run it again. The fibers of this process waiting for one
      lease's release share one such request, one thread and one pipe, which a
      look joins while it is unanswered and the last waiter to leave withdraws.
      [on_wait ()] is called once if the lease is held, before the wait. A
      cancelled wait answers at the cancel, as {!with_exclusive}'s does. The
      path checks are those of {!with_exclusive}. *)

  val kernel_requests : unit -> int
  (** [kernel_requests ()] is the number of blocking [flock] requests this
      process has made for a lease, each on a thread and a pipe of its own. *)
end
