(** The crash model behind {!Chaos.Crash}. *)

(** What kind of un-synced change a journal entry records. *)
type op_kind =
  | Data  (** A write or truncation; offset and length locate it. *)
  | Create  (** The open that created the file. *)
  | Mkdir
  | Unlink
  | Rmdir
  | Symlink of { target : string }  (** A new symlink to [target]. *)
  | Rename of { dest : string }  (** An entry move to [dest]. *)

type unsynced = {
  path : string;
  kind : op_kind;
  offset : int;
  length : int;
  seq : int;
}
(** An un-synced change: [path] as opened, [kind], the byte [offset] and
    [length] of a {!Data} write (a truncation reports [offset] = new length,
    [length] = 0; directory operations report both as [0]), and the
    program-order [seq]. *)

(** How the post-crash image reconstructs from the un-synced changes. *)
type policy =
  | Drop_unsynced
      (** Every un-synced write is lost and every uncommitted directory
          operation is rolled back; only committed state survives. *)
  | Reorder_unsynced of int
      (** Seeded: each un-synced write survives on an even coin and the
          survivors are applied in a seeded-shuffled order, so a later write may
          land while an earlier one is lost. Uncommitted directory operations
          survive as a seeded-length prefix of program order: metadata never
          reorders. The [int] is the seed; the same seed and workload reproduce
          the same image. *)
  | Survive of (unsynced -> bool)
      (** Scripted: an un-synced write survives iff the predicate holds;
          survivors keep program order. An uncommitted directory operation
          survives iff the predicate holds for it {e and} every earlier
          uncommitted directory operation survived (the prefix rule). It pins an
          exact scenario, for example keeping a generation pointer but dropping
          the data block it references. *)

(** When a crash fires while the workload runs. *)
type trigger =
  | Manual  (** Only an explicit {!crash} (or {!post_crash}) fires it. *)
  | After_write of { path : string; file_offset : int }
      (** Crash right after the write covering that offset in that file commits,
          before any following sync. *)
  | Nth_op of int
      (** Crash on the [n]th durability op (writes, syncs and directory
          operations, 1-based). *)
  | After_dir_op of { kind : op_kind; path : string }
      (** Crash once the directory operation of that {!type-op_kind} on that
          path has entered the metadata journal, and before any following
          operation can commit it: the window a directory operation with no
          barrier of its own leaves open. [kind] and [path] are matched
          structurally, exactly as {!type-unsynced} records them, so a {!Rename}
          names its destination and a {!Symlink} its target. *)
  | After_nth_dir_op of { n : int; kind : op_kind; path : string }
      (** As {!After_dir_op}, once the [n]th directory operation of that
          {!type-op_kind} on that path (1-based) has entered the journal: the
          window of a path a workload renames into more than once, such as a ref
          a run commits to twice. *)

(** What a crash image holds of a change that reached the store other than
    through the wrapper: by name, through a carried descriptor, or from a
    process the workload started. *)
type outside =
  | Dropped
      (** Nothing: the image is rebuilt from the model alone, so such a change
          is gone from it whatever the policy keeps. A workload whose every
          write goes through the wrapper is checked hardest this way. *)
  | Kept
      (** All of it, as durable. Where the model holds no change pending (no
          uncommitted journal entry names the path, and no unsynced write is on
          its file), the image holds what the store holds once [stops] returns,
          as a process that syncs its own writes leaves it on a disk. Where the
          model holds one, the policy decides, starting from what the store held
          there when the wrapper first changed it, and a barrier on a directory
          another writer made commits what the wrapper put in it. The model sees
          no other writer's barriers, so each of its changes counts as synced:
          the guarantee a test checks this way is over the wrapper's writes,
          with the other writers' kept. For a workload whose processes write the
          tree beside it. *)

type t
(** A crash controller: tracks durability across the files opened through it and
    holds the crashed image after a crash. *)

type base_dir = Eio.Fs.dir_ty Eio.Path.t
(** The backing store handed back after a crash. *)

val v :
  ?policy:policy ->
  ?trigger:trigger ->
  ?outside:outside ->
  ?stops:(unit -> unit) ->
  unit ->
  t
(** [v ()] is a fresh controller. The policy defaults to {!Drop_unsynced}, the
    trigger to {!Manual} and [outside] to {!Dropped}. [stops ()] ends, as the
    power cut does, what writes to the store outside the wrapper (processes the
    workload started), and returns once it has: the crash calls it before it
    rebuilds the image, so nothing reaches the image after the cut. It does
    nothing by default. *)

val wrap : t -> _ Eio.Path.t -> [ `Close | Eio.Fs.dir_ty ] Eio.Path.t
(** [wrap t base] is [base] with durability tracked by [t]; files and
    subdirectories opened through it stay wrapped and share [t]. Closing the
    wrapper leaves [base] open, as {!Chaos.val-wrap} does.

    The model's authority is the wrapper, not a carried descriptor: a write or
    barrier issued on the descriptor is not in the journal. A file's writes stay
    un-synced until {!Eio.File.sync} or {!Eio_fs_sync.sync_file} reaches it
    through the wrapper. Under {!Dropped} a crash rebuilds the tree from the
    model alone, so a change made outside the wrapper is gone from the
    post-crash image; under {!Kept} it stays. A file of the base given to
    {!Eio_fs_sync.adopt} is tracked as one opened through the wrapper. *)

val crash : t -> unit
(** [crash t] triggers a crash now: it reconstructs the post-crash image per
    {!policy} and rewrites the base to it in place: an entry that already holds
    what the image says keeps its inode and times, as on a disk. A second call
    does nothing. After a crash, every operation through the wrapper (a read, a
    write, a sync, an open, a stat or a directory operation) fails with an
    {!Eio.Io} exception ("power lost") and leaves the image as it is; re-read
    through {!post_crash}. *)

val is_crashed : t -> bool
(** [is_crashed t] is [true] once a crash has fired. *)

val base_dir : _ Eio.Resource.t -> Eio.Fs.dir_ty Eio.Resource.t option
(** [base_dir dir] is the directory wrapped by {!wrap}, when [dir] is such a
    wrapper or a directory opened through one. Backend extensions use it only
    after the wrapper has observed the path operation that precedes their own
    operation, and only for state the model does not track: a lock. *)

val post_crash : t -> base_dir
(** [post_crash t] crashes [t] if it has not already crashed, and is the base
    directory over the crashed image: a fresh, unperturbed handle that a test
    re-mounts and re-reads through.

    @raise Invalid_argument if [t] was never {!wrap}ped. *)

val sync_metadata : t -> unit
(** [sync_metadata t] commits the metadata journal: every pending directory
    operation becomes durable, as fsync(2) on the enclosing directories would
    make it. The model's stand-in for the directory-fsync barrier Eio cannot
    express; a store whose recovery depends on directory-entry durability calls
    this wherever production code fsyncs a directory. *)

val unsynced : t -> unsynced list
(** [unsynced t] lists the changes not yet made durable, in program order. *)

val pp_unsynced : unsynced Fmt.t
(** [pp_unsynced] formats an un-synced change for logs and test failures. *)
