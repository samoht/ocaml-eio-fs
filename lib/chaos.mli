(** An adversarial {!Eio.Fs.dir} wrapper for fault-injection testing.

    {!wrap} composes with any base directory capability, such as the in-memory
    backend from {!Eio_fs.Fs} or a real filesystem, and perturbs reads, writes,
    syncs, opens, stats and directory reads according to a {!Schedule.t}. A
    schedule is either {e seeded} (deterministic pseudo-random faults, for
    fuzzing) or {e scripted} (an inspectable list of rules, for pinning an exact
    scenario such as a torn write during a superblock flush).

    All injected faults surface as ordinary {!Eio.Io} exceptions, so code under
    test cannot distinguish an injected failure from a real backend failure. *)

type code = [ `Enoent | `Eacces | `Enospc | `Eio ]
(** POSIX-style error codes an injected fault can surface. *)

(** The fault kinds the wrapper can inject. Byte counts on the short-read,
    short-write and torn-write faults are relative to the current operation's
    buffer. *)
module Fault : sig
  type kind =
    [ `Short_read
    | `Read_error
    | `Short_write
    | `Torn_write
    | `Write_error
    | `Sync_error
    | `Open_error
    | `Stat_error
    | `Swap ]
  (** The family a fault belongs to. [`Swap], a name replaced under the
      operation, is scripted-only, so a seeded schedule never generates it. *)

  type t =
    | Short_read of int
        (** Deliver at most [n] bytes of the requested read ([n >= 1]), forcing
            the caller to loop. *)
    | Read_error of code  (** Deliver nothing, raise a read error. *)
    | Short_write of int
        (** Accept at most [n] bytes of the offered write ([n >= 1]), forcing
            the caller to loop. *)
    | Torn_write of int
        (** Commit [n] bytes to the base, then raise: bytes reach the store but
            the operation reports failure. *)
    | Write_error of code  (** Commit nothing, raise a write error (ENOSPC). *)
    | Sync_error of code  (** Fail a flush/sync. *)
    | Open_error of code  (** Fail an open/open_dir. *)
    | Stat_error of code  (** Fail a stat. *)
    | Swap_symlink of string
        (** Perform the operation, then replace its path with a symlink to the
            given target: the check-to-use window a TOCTOU exploits. On a stat,
            the stat sees the original file while the following open resolves to
            the symlink; on an open, the caller keeps its handle while the path
            afterwards answers about the target. *)
    | Stat_unlinked
        (** Answer a stat with no link, as a stat of a path answers when another
            process renames a file over that path between the stat's lookup and
            its read of the attributes (APFS and XFS both do). Only a stat takes
            it, and only from a scripted schedule. *)

  val equal : t -> t -> bool
  (** [equal a b] is [true] when [a] and [b] are the same fault. *)

  val pp : t Fmt.t
  (** [pp] formats a fault for logs and test failures. *)
end

(** An operation the schedule is consulted about before it is performed. *)
module Op : sig
  type kind = [ `Read | `Read_dir | `Write | `Sync | `Open | `Stat ]
  (** [`Read_dir] covers both directory enumeration entry points. It accepts
      {!Fault.Read_error}, never byte-oriented short reads. *)

  type t = {
    kind : kind;
    path : string;
    file_offset : int;  (** byte offset for reads/writes, [0] otherwise *)
    length : int;  (** bytes requested/offered, [0] otherwise *)
  }

  val pp : t Fmt.t
  (** [pp] formats an operation for logs and test failures. *)
end

(** The fault schedule: an inspectable value driving fault injection. *)
module Schedule : sig
  type trigger =
    | Nth_op of int
        (** Fire on the [n]th operation the schedule is consulted for (1-based,
            counting reads, directory reads, writes, syncs, opens and stats). *)
    | Op_on_path of { kind : Op.kind; path : string }
        (** Fire on the first [kind] operation on [path]. *)
    | Nth_op_on_path of { n : int; kind : Op.kind; path : string }
        (** Fire on the [n]th [kind] operation on [path] (1-based), counting
            from the schedule's first operation whether or not a rule fired on
            the earlier ones: the fault falls on a chosen later open or read of
            a file the code under test also opens before it. *)
    | Write_covering of { path : string; file_offset : int }
        (** Fire on the first write on [path] whose byte range covers
            [file_offset]. Best paired with a write that starts at a known
            offset, since the fault's byte count is operation-relative. *)

  type rule = { trigger : trigger; fault : Fault.t }
  type config = { probability : float; kinds : Fault.kind list }
  type t

  val empty : t
  (** [empty] injects nothing: a pure pass-through wrapper. *)

  val scripted : rule list -> t
  (** [scripted rules] fires each rule the first time an operation matches its
      trigger. A fired rule is consumed; unmatched rules never fire. This pins
      an exact scenario: for example, a single {!Write_covering} rule carrying a
      {!constructor-Torn_write} fault reproduces a torn superblock flush at a
      chosen offset. *)

  val observing : (Op.t -> unit) -> t -> t
  (** [observing f t] is [t] with [f] called on every operation the wrapper
      consults the schedule about, before the schedule decides what to inject.
      It injects nothing of its own, so [observing f empty] is a pass-through
      wrapper that reports what the code under test asked the filesystem for.

      This is how a caller's cost is asserted in the unit the work is measured
      in rather than in seconds: how many reads a scan issues over a file is a
      property of the code, where the wall it takes to issue them is a property
      of the machine it ran on. *)

  val seeded :
    ?probability:float -> ?kinds:Fault.kind list -> seed:int -> unit -> t
  (** [seeded ~seed ()] injects deterministic pseudo-random faults. For each
      operation it fires a fault with the configured {!field-probability}
      (default [0.5]), choosing uniformly among the enabled {!field-kinds}
      (default: all) applicable to that operation. The same [seed] and operation
      sequence always yield the same fault sequence. *)

  val next : t -> Op.t -> Fault.t option
  (** [next t op] advances the schedule by one operation and is the fault to
      inject, if any. {!wrap} calls it; it is exported to test a schedule in
      isolation. *)

  val pp : t Fmt.t
  (** [pp] formats a schedule for logs (a seed or the count of pending rules).
  *)
end

val wrap : Schedule.t -> _ Eio.Path.t -> [ `Close | Eio.Fs.dir_ty ] Eio.Path.t
(** [wrap schedule base] is [base] with operations perturbed by [schedule];
    opened files and subdirectories stay wrapped and share [schedule]. The
    base's other directory capabilities remain available, including a native
    process working directory. Operations issued directly through those backend
    capabilities or by a child process do not consult [schedule]; faults cover
    the wrapped directory and file operations, not native descriptor syscalls.

    The wrapper answers for the base it was given but does not own it: closing
    the wrapper leaves the base open, while closing a directory opened through
    the wrapper closes that directory. It reports the base's
    {!Eio_fs_sync.Process_local}, and a file opened read-write carries the
    base's descriptor where there is one. The file registers
    {!Eio_fs_sync.File_sync} so a barrier through {!Eio_fs_sync.sync_file}
    reaches the schedule's own sync. The wrapper registers {!Eio_fs_sync.Adopt}:
    a file of the base the caller already holds, given to {!Eio_fs_sync.adopt},
    is wrapped as one opened through it, the schedule consulted as for that
    open. *)

val base_dir : _ Eio.Resource.t -> Eio.Fs.dir_ty Eio.Resource.t option
(** [base_dir dir] is the directory wrapped by {!wrap}, when [dir] is such a
    wrapper. Backend extensions use it only after the wrapper has observed the
    path operation that precedes their own operation. *)

module Crash = Chaos_crash
(** A power-loss durability model over a base directory capability.

    Every write is tracked as un-synced until a successful {!Eio.File.sync}
    makes that file's prior writes durable. A crash rewrites the base to a
    post-crash image in which un-synced writes may be dropped or reordered,
    which demonstrates the classic missing-{!Eio.File.sync} hazard.

    {b Directory operations are journaled.} Creation, [mkdir], [unlink],
    [rmdir], [symlink] and [rename] enter a metadata journal in program order;
    {!sync_metadata} commits it whole, and a directory barrier commits only the
    entries of that directory. At a crash the policy decides how much of the
    uncommitted suffix survives, always a prefix of program order, and a dropped
    operation is rolled back whole. *)
