(** The POSIX durability barrier at full platform strength, advisory file
    locking, filesystem capacity, and the sparse map.

    The portable machinery lives in {!Eio_fs_sync}; this facade is for programs
    that link unix anyway and want the strongest barrier the platform offers: on
    Darwin {!full_fsync} reaches the platter where the portable route's fsync
    stops at the drive's cache. {!with_lock} takes a shared or exclusive
    advisory lock over a rendezvous file, and {!statvfs}, {!seek_data},
    {!seek_hole} and {!extents} answer the questions about capacity and
    sparseness that [Unix] cannot. *)

val full_fsync : Unix.file_descr -> unit
(** [full_fsync fd] pushes [fd]'s data through to stable storage. On Darwin it
    is [fcntl F_FULLFSYNC], falling back to [fsync] on a filesystem that refuses
    it (SMB, exFAT); elsewhere it is [fsync].

    @raise Unix.Unix_error as [fsync]. *)

type statvfs = {
  block_size : int64;
  total_blocks : int64;
  free_blocks : int64;
  available_blocks : int64;
  transfer_size : int64;
}
(** Raw filesystem capacity returned by POSIX [statvfs]. [block_size] is the
    fragment size [f_frsize], the unit of [total_blocks] ([f_blocks]),
    [free_blocks] ([f_bfree]) and [available_blocks] ([f_bavail]);
    [transfer_size] is [f_bsize], the filesystem's preferred transfer size,
    which counts nothing. [free_blocks] and [available_blocks] differ by the
    reserve kept for the privileged user, so a caller needs both to say whether
    a filesystem is full from an unprivileged writer's position. *)

val statvfs : _ Eio.Path.t -> statvfs
(** [statvfs path] reports the fragment size, total blocks, free blocks, blocks
    available to an unprivileged process and the preferred transfer size of the
    filesystem holding [path]. The call is made on a system thread.

    @raise Unix.Unix_error as POSIX [statvfs].
    @raise Invalid_argument if [path] has no native Unix representation. *)

val volume_used : _ Eio.Path.t -> int64
(** [volume_used path] is the bytes the volume holding [path] uses itself. On
    Darwin it is the volume's [ATTR_VOL_SPACEUSED] ([getattrlist]), what
    [diskutil] gives as its Volume Used Space: an APFS volume shares its
    container's space with the container's other volumes, and [statfs] and
    {!statvfs} both give the container's size and free space, so their
    difference is all the container holds. Elsewhere it is [statfs]'s blocks
    less its free blocks, a filesystem being a volume of its own. The call is
    made on a system thread.

    @raise Unix.Unix_error as [getattrlist] or [statfs].
    @raise Invalid_argument if [path] has no native Unix representation. *)

type space = {
  free : int64;
      (** The bytes an unprivileged writer may still write: {!statvfs}'s
          available blocks. *)
  used : int64;  (** The bytes the volume uses itself ({!volume_used}). *)
}
(** The type for the space of a volume: what is free to a writer and what the
    volume uses, never the size of a container it shares. *)

val space : _ Eio.Path.t -> space
(** [space path] is the space of the volume holding [path], its free bytes read
    by {!statvfs} and its used ones by {!volume_used}.

    @raise Unix.Unix_error as {!statvfs} or {!volume_used}.
    @raise Invalid_argument if [path] has no native Unix representation. *)

(** {2 Copy-on-write clones} *)

val clone_tree : _ Eio.Path.t -> _ Eio.Path.t -> bool
(** [clone_tree src dst] clones the file [src], or the directory [src] with
    everything under it, to [dst], which must not exist, in one copy-on-write
    operation that shares the data blocks: [clonefile(2)] on Darwin. The clone
    keeps modes, times, symbolic links and extended attributes, and is owned by
    the caller. It is [true] iff it cloned, and [false], with nothing written,
    when the file system has no such operation or [src] and [dst] are on two
    volumes. Linux clones one file at a time ([FICLONE]) and has no call for a
    tree, so there it is always [false]: a tree cloned file by file costs a call
    per entry, which a caller that wants it walks itself. The call is made on a
    system thread; a clone of a directory is one call whatever it holds.

    @raise Unix.Unix_error
      as [clonefile]: [dst] exists, [src] does not, permission is denied.
    @raise Invalid_argument if a path has no native Unix representation. *)

val clone_files : (_ Eio.Path.t * _ Eio.Path.t) list -> unit
(** [clone_files pairs] puts the bytes of each file [src] of [pairs] at its
    [dst] with no copy: a copy-on-write clone where the volume shares blocks
    ({!clone_tree}), else a hard link to [src], which [dst] must then never be
    written through. The directories above the [dst]s are made first, each once;
    a [dst] already there is replaced by a rename, never half there. It is one
    call on a system thread for all of [pairs]: a hand-off each costs more than
    a clone. Nothing is synced.

    @raise Unix.Unix_error
      at the first that fails: a [src] missing, permission denied, two volumes.
    @raise Invalid_argument if a path has no native Unix representation. *)

val publish_files : (_ Eio.Path.t * _ Eio.Path.t) list -> unit
(** [publish_files moves] makes each written file [tmp] of [moves] durable and
    moves it to its [dst], durably, together: every [tmp] synced and then the
    device's cache flushed once ({!full_fsync}), each renamed onto its [dst]
    (one there already replaced), the directories above the [dst]s made where
    missing, then each of them and the one holding its name synced and the cache
    flushed once more. So a [dst] never names bytes a crash could lose, and the
    device is flushed twice whatever [moves] holds, where a {!full_fsync} of
    each file and directory flushed it for each. It is one call on a system
    thread.

    @raise Unix.Unix_error at the first that fails: a [tmp] missing.
    @raise Invalid_argument if a path has no native Unix representation. *)

val remove_files : _ Eio.Path.t list -> unit
(** [remove_files paths] unlinks each file of [paths], one missing skipped, then
    syncs each directory that held one and flushes the device once
    ({!full_fsync}), in one call on a system thread: a hand-off per file made a
    removal of a million wait on the scheduler for each.

    @raise Unix.Unix_error at the first that cannot be removed.
    @raise Invalid_argument if a path has no native Unix representation. *)

val clone_trees : _ Eio.Path.t -> _ Eio.Path.t -> string list -> bool
(** [clone_trees src dst names] clones each [src/name] to [dst/name] with
    {!clone_tree}, the directories above each made first, all or none: on the
    first that does not clone, or whose clone fails, each cloned before it is
    removed and it is [false]. A [name] may hold several segments, as
    [_build/default]. *)

(** {2 Removable trees} *)

val grant_owner : _ Eio.Path.t -> unit
(** [grant_owner p] grants its owner read, write and search on the directory [p]
    and on each directory under it, so that every entry of the tree can be
    unlinked: a tree that a program made read-only, then left when it was
    killed, refuses any removal. Symbolic links are not followed, so the walk
    stays in [p]'s tree. A directory that cannot be granted or read is left as
    it is, for the removal to name; a [p] that is not a directory is left alone.
    It costs a stat per entry and a listing per directory. *)

val grant_owners : _ Eio.Path.t -> string list -> unit
(** [grant_owners dir names] is {!grant_owner} of each [dir/name] in turn, a
    [name] of several segments, as [_build/default], among them. *)

val granting : _ Eio.Path.t -> (unit -> ('a, 'e) result) -> ('a, 'e) result
(** [granting p f] is [f ()] and, when it is [Error], [f ()] once more after
    {!grant_owner} on [p]: a removal that a tree left read-only refused is tried
    again once its owner can unlink every entry, and one that succeeds costs no
    walk. *)

val revoke_writes : _ Eio.Path.t -> unit
(** [revoke_writes p] removes every write bit from the file or directory [p] and
    from each file and directory under it. An entry that has none is left as it
    is, since a chmod moves its change time even to the same mode, and a
    symbolic link is neither followed nor changed. It costs a stat per entry and
    a listing per directory.

    @raise Failure naming an entry that is no file, directory or symbolic link.
    @raise Eio.Io when an entry cannot be read or changed. *)

(** {2 Positioned calls} *)

val pread :
  Unix.file_descr -> file_offset:int -> bytes -> pos:int -> len:int -> int
(** [pread fd ~file_offset buf ~pos ~len] reads up to [len] bytes of [fd] from
    byte [file_offset] into [buf] at [pos], and is the count read, [0] at the
    end of the file. This is POSIX [pread], which [Unix] does not bind: one
    call, and [fd]'s own offset is left where it was, so readers sharing [fd]
    need no lock. A read takes at most 65536 bytes, and is retried on [EINTR].
    Other threads run during the call.

    @raise Invalid_argument
      if [file_offset], [pos] or [len] is negative or [pos + len] is past the
      end of [buf].
    @raise Unix.Unix_error as [pread]. *)

val pread_cached :
  Unix.file_descr -> file_offset:int -> bytes -> pos:int -> len:int -> int
(** [pread_cached fd ~file_offset buf ~pos ~len] is {!pread} for a read the
    operating system's page cache answers, such as a database page read again: a
    read of at most 65536 bytes keeps the OCaml runtime lock, and lands in [buf]
    with no copy, which costs less than giving the lock up and taking it back.
    On Linux it asks with [RWF_NOWAIT] and gives the lock up only for a read
    that would wait on the device; elsewhere it keeps the lock whatever the read
    waits on, so no other thread of the domain runs, and no other domain
    completes a minor collection, until it returns. A longer read is {!pread}'s.
    A program whose other domains must not wait on a read takes {!pread}.

    @raise Invalid_argument
      if [file_offset], [pos] or [len] is negative or [pos + len] is past the
      end of [buf].
    @raise Unix.Unix_error as {!val-pread}. *)

val pwrite :
  Unix.file_descr -> file_offset:int -> string -> pos:int -> len:int -> int
(** [pwrite fd ~file_offset buf ~pos ~len] writes up to [len] bytes of [buf]
    from [pos] to [fd] at byte [file_offset], and is the count written. This is
    POSIX [pwrite]: one call, and [fd]'s own offset is left where it was. A
    write takes at most 65536 bytes, and is retried on [EINTR]. Other threads
    run during the call.

    @raise Invalid_argument
      if [file_offset], [pos] or [len] is negative or [pos + len] is past the
      end of [buf].
    @raise Unix.Unix_error as [pwrite]. *)

(** The positioned calls of a file that answers them itself. *)
module type POSITIONED = sig
  type t

  val pread : t -> file_offset:int -> bytes -> pos:int -> len:int -> int
  (** [pread] is {!val-pread} on the file. *)

  val pread_cached : t -> file_offset:int -> bytes -> pos:int -> len:int -> int
  (** [pread_cached] is {!val-pread_cached} on the file. *)

  val pwrite : t -> file_offset:int -> string -> pos:int -> len:int -> int
  (** [pwrite] is {!val-pwrite} on the file. *)
end

type (_, _, _) Eio.Resource.pi +=
  | Positioned :
      ( 't,
        (module POSITIONED with type t = 't),
        [> `Positioned ] )
      Eio.Resource.pi
        (** The operations a file registers in its resource handler when it
            answers positioned calls itself. A program that reads and writes a
            file through its descriptor, past [Eio.File], asks this first: a
            wrapper that carries the descriptor it stands in front of (to count,
            observe or alter its calls) registers it, and every call then goes
            through the wrapper. *)

(** {2 The sparse map} *)

val seek_data : Unix.file_descr -> int64 -> int64 option
(** [seek_data fd offset] is the next offset at or after [offset] that starts
    allocated data, and [None] when there is none. This is [lseek(SEEK_DATA)],
    which [Unix.lseek] has no whence for. The offset is absolute and the call
    moves [fd]'s position as [lseek] does. The call is made on a system thread.

    @raise Unix.Unix_error as [lseek]. *)

val seek_hole : Unix.file_descr -> int64 -> int64 option
(** [seek_hole fd offset] is the next offset at or after [offset] that starts a
    hole, and [None] when there is none. This is [lseek(SEEK_HOLE)].

    @raise Unix.Unix_error as [lseek]. *)

type extent = { logical : int64; physical : int64; length : int64 }
(** One physical piece a file's bytes are stored in: [length] bytes of the file
    starting at [logical] live at [physical] on the device. {!seek_data} and
    {!seek_hole} give the file's logical map; this gives its physical one. *)

val extents :
  Unix.file_descr -> offset:int64 -> length:int64 -> max:int -> extent list
(** [extents fd ~offset ~length ~max] is the physical extents backing
    [[offset], [offset + length])], in increasing logical order, at most [max]
    of them. This is [F_LOG2PHYS_EXT] on Darwin and [FS_IOC_FIEMAP] on Linux,
    neither of which [Unix] binds. The file is written back first, so the bytes
    written before the call are placed.

    Bytes with no device address are stepped over: a hole, which {!seek_data}
    may call data since [lseek] lets a filesystem report a hole as data, and
    bytes written since the call began. An extent allocated and not yet written
    holds its blocks, so it is answered. The answer ends at the end of the range
    or at [max]; a walk steps past the last extent returned and asks again,
    ending when the answer is empty. [max] is the batch, so one system-thread
    hop covers many extents.

    @raise Invalid_argument
      if [max] is not between 1 and 65536, or [offset] or [length] is negative.
    @raise Unix.Unix_error
      as the platform call, and [ENOSYS] on a platform that has neither. *)

val held_dir : sw:Eio.Switch.t -> _ Eio.Path.t -> Eio_unix.Fd.t
(** [held_dir ~sw dir] is a descriptor on the directory [dir], resolved once
    beneath [dir]'s capability and held open until [sw] ends: it names that
    directory whatever path names it afterwards, as a working directory a child
    is to start in.

    @raise Eio.Io if [dir] cannot be opened.
    @raise Invalid_argument
      if [dir]'s backend holds no descriptor for the directory. *)

val sync_dir : _ Eio.Path.t -> unit
(** [sync_dir dir] makes [dir]'s entries durable: the barrier a commit protocol
    issues after renaming a file into place. A backend that registers a
    {!Eio_fs_sync.Dir_sync} answers through it; a plain POSIX directory is
    opened and {!full_fsync}ed on the descriptor that open returns, which
    resolves every component beneath [dir]'s capability. The open and the
    barrier are made off the calling fiber's thread.

    @raise Eio.Io if [dir] cannot be opened for its barrier.
    @raise Unix.Unix_error as [fsync]. *)

val sync_file : _ Eio.File.rw -> unit
(** [sync_file file] makes [file]'s data durable: the barrier a commit protocol
    issues over the bytes it wrote. A backend that registers a
    {!Eio_fs_sync.File_sync} answers through it, which is asked before any
    descriptor [file] carries, so a model of power loss observes the barrier; a
    plain POSIX file is {!full_fsync}ed on its descriptor. The barrier is made
    off the calling fiber's thread.

    @raise Unix.Unix_error as [fsync]. *)

val lock_range :
  Unix.file_descr -> [ `Read | `Write | `Unlock ] -> at:int -> len:int -> unit
(** [lock_range fd kind ~at ~len] sets a POSIX record lock of [kind] on the
    [len] bytes of [fd]'s file from byte [at], without waiting (fcntl
    [F_SETLK]), placed from the start of the file. [fd]'s file offset does not
    move, where {!Unix.lockf} places its range at the offset and so has to be
    preceded by a seek. A lock this process holds there already is replaced.

    @raise Unix.Unix_error
      with [EAGAIN] or [EACCES] where another process holds a lock that
      conflicts. *)

val range_locked : Unix.file_descr -> at:int -> len:int -> bool
(** [range_locked fd ~at ~len] is [true] iff another process holds a record lock
    that would refuse a write lock on the [len] bytes of [fd]'s file from byte
    [at] (fcntl [F_GETLK]). This process's own locks never count. *)

val range_holder : Unix.file_descr -> at:int -> len:int -> int option option
(** [range_holder fd ~at ~len] is [Some (Some pid)] where process [pid] holds a
    record lock that would refuse a write lock on the [len] bytes of [fd]'s file
    from byte [at] (fcntl [F_GETLK]), [Some None] where one is held and the
    kernel names no process, and [None] where none is. This process's own locks
    never count. *)

(** A process's presence in a file, published for as long as it stands.

    Process [PID] is present in a file while it holds a shared record lock on
    the file's byte [PID] (fcntl [F_SETLK]), which the kernel lets go with the
    process, so a present process that dies is present no more; another process
    looks at it with [F_GETLK], taking no lock. Holds nest: the first takes the
    lock and the last to end lets it go. The process keeps one descriptor on the
    file for its life, as closing any descriptor on the file would drop its
    locks there. *)
module Presence : sig
  val hold : sw:Eio.Switch.t -> _ Eio.Path.t -> unit
  (** [hold ~sw file] makes this process present in [file] until [sw] ends,
      [file] made with mode [0o644] where it is missing. A file this process can
      neither make nor open, or whose lock the kernel refuses, publishes
      nothing: the process reads as absent. *)

  val held : _ Eio.Path.t -> int -> bool
  (** [held file pid] is whether process [pid] is present in [file] now: this
      process by its count of holds, as [F_GETLK] names none of its own locks,
      and another by the lock on its byte. [false] where [file] can be neither
      made nor opened, or its lock cannot be looked at. *)
end

val exclusive_rename : Eio_fs_sync.Rename.t
(** [exclusive_rename] is the POSIX backend for atomic no-replace publication.
    Directory wrappers are consulted before resolving the source and target
    parents through their capabilities. Linux uses
    [renameat2(RENAME_NOREPLACE)], Darwin uses [renameatx_np(RENAME_EXCL)];
    unsupported platforms or filesystems refuse. An existing target, including a
    symbolic link, is never overwritten. *)

val set_times :
  ?atime:[ `Now | `At of float ] ->
  ?mtime:[ `Now | `At of float ] ->
  _ Eio.Path.t ->
  unit
(** [set_times ?atime ?mtime path] sets the access and modification times of
    [path]: [`At t] to [t] seconds since the epoch, to the nanosecond, and
    [`Now] to the current time. An absent time is left as it is. [path]'s parent
    is resolved once through its capability, by {!Eio.Path}'s confinement, and
    [utimensat(2)] runs on that open directory with [AT_SYMLINK_NOFOLLOW], off
    the calling fiber's thread: a final symbolic link has its own times set,
    never its target's.

    @raise Eio.Io as {!Eio.Path} does, with [Not_found] for a missing [path].
    @raise Invalid_argument
      if [path] has no file name, or its directory is not a POSIX one. *)

val mkfifo : perm:Eio.File.Unix_perm.t -> _ Eio.Path.t -> unit
(** [mkfifo ~perm path] makes [path] a new FIFO special file with permission
    bits [perm], less the process's umask, as {!Eio.Path.mkdir} does. [path]'s
    parent is resolved once through its capability, by {!Eio.Path}'s
    confinement, and [mkfifoat(2)] runs on that open directory off the calling
    fiber's thread: an existing [path], a symbolic link included, is never
    replaced or followed.

    The FIFO opens through {!Eio.Path.open_in} and {!Eio.Path.open_out}, each
    end in its own fiber: neither open blocks the domain while it waits for the
    other end.

    @raise Eio.Io
      as {!Eio.Path} does, with [Already_exists] for an existing [path].
    @raise Invalid_argument
      if [path] has no file name, or its directory is not a POSIX one. *)

val access : [ `Read | `Write | `Execute ] list -> _ Eio.Path.t -> bool
(** [access modes path] is [true] iff the effective user and group may do each
    of [modes] to [path]; [access [] path] is [true] iff [path] exists. [path]'s
    parent is resolved once through its capability, by {!Eio.Path}'s
    confinement, and [faccessat(2)] runs on that open directory with
    [AT_EACCESS | AT_SYMLINK_NOFOLLOW], off the calling fiber's thread. A final
    symbolic link is read and its target resolved in turn beneath [path]'s
    parent through the same capability, never followed by the kernel. A missing
    [path], a missing or unsearchable parent and a parent that is no directory
    answer [false], as [access(2)] fails for them. The answer may change before
    the caller acts on it: where the probe guards an operation, attempt the
    operation instead.

    @raise Eio.Io
      as {!Eio.Path} does, with [Permission_denied] for a name or a link target
      outside the capability, and {!Eio.Fs.Symlink} after 40 links.
    @raise Invalid_argument
      if [path], or a link target, has no file name, or its directory is not a
      POSIX one. *)

val open_terminal :
  sw:Eio.Switch.t -> _ Eio.Path.t -> Eio_unix.File.rw_ty Eio.Resource.t
(** [open_terminal ~sw path] is the terminal or console device [path], open for
    reading and writing until [sw] finishes, never as the process's controlling
    terminal ([O_NOCTTY]): {!Eio.Path.open_out} makes it the controlling
    terminal of a Linux session leader that has none, such as PID 1. The open
    does not wait for a serial line's carrier. [path]'s parent is resolved
    through its capability, by {!Eio.Path}'s confinement, and a final symbolic
    link is read and its target resolved again from the link's parent the same
    way, up to 40 links: a link out of the capability is refused. The descriptor
    is {!Eio_unix.Resource.fd}'s, for {!Eio_unix.Pty.Tc}.

    @raise Eio.Io
      as {!Eio.Path} does, with [Not_found] for a missing [path],
      [Permission_denied] for a link out of the capability and {!Eio.Fs.Symlink}
      past 40 links.
    @raise Invalid_argument
      if [path] has no file name, or its directory is not a POSIX one. *)

val link : existing:_ Eio.Path.t -> _ Eio.Path.t -> unit
(** [link ~existing path] makes [path] a second name, a hard link, for the file
    [existing]. Each of the two parents is resolved once through its own
    capability, by {!Eio.Path}'s confinement, and [linkat(2)] runs on the two
    open directories with no flags, off the calling fiber's thread: a final
    symbolic link at [existing] is linked itself, never followed, and an
    existing [path], a symbolic link included, is never replaced.

    @raise Eio.Io
      as {!Eio_unix.Err.v} classifies the failure: {!Eio.Fs.Already_exists} when
      [path] exists, {!Eio.Fs.Not_found} when [existing] or a parent is missing,
      {!Eio.Fs.Permission_denied} when a parent lies outside its capability,
      when the system refuses ([EPERM], [EACCES]) and across two filesystems
      ([EXDEV]), each carrying its {!Eio_unix.Unix_error}, {!Eio.Fs.Symlink}
      when [existing] has as many links as its filesystem allows ([EMLINK]), and
      {!Eio.Exn.Not_available} when the filesystem has no hard links
      ([EOPNOTSUPP]).
    @raise Invalid_argument
      if either path has no file name, or its directory backend has no
      descriptor. *)

val realpath : 'a Eio.Path.t -> 'a Eio.Path.t
(** [realpath path] is the canonical name of the file [path] names, beneath
    [path]'s own capability: every symbolic link along it resolved, and no
    ["."], [".."] or empty segment left. The name is relative to the
    capability's directory, [""] for that directory itself, or absolute when
    [path] or a link along it is.

    A relative [path] is walked from the capability's directory and an absolute
    one from its ["/"], which a confined capability refuses as {!Eio.Path} does.
    Each directory is opened from the one before it with [openat(2)] and
    [O_NOFOLLOW], and a link's target, read with [readlinkat(2)], continues from
    the link's directory, or from the capability's ["/"] when it is absolute. A
    [".."] returns to the directory opened before, never past the one the walk
    started from, and [".."] of ["/"] is ["/"]. The walk runs off the calling
    fiber's thread. Every component exists, and a name followed by ["/"] is a
    directory, as for [realpath(3)].

    @raise Eio.Io
      with {!Eio.Fs.Permission_denied} for an absolute name beneath a capability
      that refuses ["/"], and carrying {!Outside_capability} for a [".."] past
      the capability's directory, even where {!Eio.Path} allows it (the
      unconfined root, for a relative [path]); with {!Eio.Fs.Symlink} after
      following 40 links, a cycle included; with {!Eio.Fs.Not_found} for a
      missing component; and as {!Eio_unix.Err.v} classifies any other failure,
      such as a component followed by more that is not a directory.
    @raise Invalid_argument if the capability's backend has no descriptor. *)

type Eio.Exn.Backend.t +=
  | Outside_capability of string
        (** Why {!realpath} refused a name: a [".."] in it, or in a link along
            it, climbs past the capability's directory. *)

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

val lock_section :
  ?block:[ `Yes | `No | `Fibers | `For of float ] ->
  ?create:[ `Never | `If_missing of Eio.File.Unix_perm.t ] ->
  ?contents:string ->
  _ Eio.Path.t ->
  Eio_fs_sync.Lock.t
(** [lock_section path] is {!with_lock} over the rendezvous [path] as the
    critical section a backend-free component takes from its deployment. Every
    way {!with_lock} can refuse the rendezvous is raised as
    {!Eio_fs_sync.Lock.Unavailable}; what the section's body raises travels out
    untouched.

    @raise Eio_fs_sync.Lock.Unavailable
      from {!Eio_fs_sync.Lock.use}, never from [lock_section] itself. *)

(** {1:xattrs Extended attributes}

    The name-value pairs a filesystem keeps beside a file's data
    ({{:https://man7.org/linux/man-pages/man7/xattr.7.html}xattr(7)}), which
    [Unix] does not bind. Both calls act on the entry [path] names, a symbolic
    link included, and never follow it: [llistxattr], [lgetxattr] and
    [lsetxattr] on Linux, [XATTR_NOFOLLOW] on Darwin. Each call is made on a
    system thread. *)

val xattrs : _ Eio.Path.t -> (string * string) list
(** [xattrs path] is every extended attribute of [path] as [(name, value)]
    pairs, in ascending byte order of name. A value is the attribute's bytes,
    NUL bytes included.

    @raise Unix.Unix_error
      as the platform call: [ENOTSUP] where the filesystem keeps none, [ENOSYS]
      on a platform with neither family.
    @raise Invalid_argument if [path] has no native Unix representation. *)

val set_xattr : _ Eio.Path.t -> string -> string -> unit
(** [set_xattr path name value] sets the extended attribute [name] of [path] to
    [value], creating it or replacing it.

    @raise Unix.Unix_error
      as the platform call: [ENOTSUP] where the filesystem keeps none, [EPERM]
      for a namespace the process may not write ([security.*] and [trusted.*]
      without privilege on Linux), [ENOSYS] on a platform with neither family.
    @raise Invalid_argument
      if [path] has no native Unix representation or [path] or [name] holds a
      NUL byte. *)

module Link = Link
module Batch = Batch

(** {1:errors System errors} *)

val unix_error : exn -> (Unix.error * string * string) option
(** [unix_error e] is [Some (code, call, arg)] when [e] is the system call
    [call] on [arg] failing with [code]: a [Unix.Unix_error], or an [Eio.Io]
    whose error is an [Eio_unix.Unix_error], directly or as the backend error of
    [Eio.Fs.Already_exists], [Not_found] or [Permission_denied]. It is [None]
    for any other exception. *)

val error_message : exn -> string
(** [error_message e] is the system's reason for the failure [e], such as
    ["File too large"]: the {!Unix.error_message} of the code {!unix_error}
    finds. An [Eio.Io] that carries no code reads as the code its class stands
    for: [Eio.Fs.File_too_large] as [EFBIG], [Symlink] as [ELOOP],
    [Already_exists] as [EEXIST], [Not_found] as [ENOENT] and
    [Permission_denied] as [EACCES]. Any other exception reads as
    {!Printexc.to_string}. *)

(** {1:removal Removing a tree} *)

type removed = {
  entries : int;  (** The files, links and directories removed. *)
  bytes : int;  (** What the non-directories removed weighed. *)
  refused : string list;
      (** Each path the removal refused, with the system's reason, in the order
          they were met; [[]] when nothing is left at the path. *)
}
(** The type for what {!remove_tree} did. *)

val remove_tree :
  ?grant:bool -> ?keep_root:bool -> ?last:string -> _ Eio.Path.t -> removed
(** [remove_tree path] removes [path] and, when it is a directory, everything
    under it, deepest first, each entry reached through [path]'s own directory
    capability ({!Batch}): a symbolic link is removed and never followed. It
    costs a stat and an unlink per entry and a listing per directory, in hops
    per directory: a directory's entries are stated in one and unlinked in the
    next, whatever they number, and the hops of different directories run at
    once, four at a time. A cancellation ends it at the next hop, so none
    outlasts one directory's entries.

    With [~keep_root:true] it removes the contents of the root directory and
    leaves that directory in place. A root that exists but is not a directory is
    refused and left untouched.

    With [~grant:true] each directory is granted its owner's read, write and
    search before it is read, as {!grant_owner} grants it. The entry [last] of
    [path], if any, is removed only once every other entry is gone, so a removal
    that fails leaves it. An entry another process removes meanwhile counts
    nothing, and a [path] that does not exist removes nothing. A refusal stops
    no other directory's removal, leaves the directories above it and [last],
    and a later call goes on with what is left. *)

val remove_tree_exn : ?grant:bool -> ?last:string -> _ Eio.Path.t -> unit
(** [remove_tree_exn path] is {!remove_tree}[ path] for a caller that answers a
    refusal as a failure.

    @raise Failure
      when the removal refused an entry, its message each refusal with its
      reason, in the order they were met, joined by ["; "]. *)

(** {1:inline Calls on the calling thread} *)

module Inline : sig
  val fs : < fs : Eio.Fs.dir_ty Eio.Path.t ; .. > -> Eio.Fs.dir_ty Eio.Path.t
  (** [fs env] is [env]'s unconfined root, [Eio.Stdenv.fs env], whose [stat],
      [open_in], [open_out], [read_link], [read_dir] and [with_dir_entries] make
      their system calls on the calling thread, where Eio_posix hands each to a
      system thread and back: a hand-off costs ten to forty microseconds of CPU,
      the call a few. A link name ending in a slash keeps the root's resolution.
      A file it opens to read makes its reads, positioned reads, [fstat], seeks
      and close on the calling thread too, and carries its descriptor
      ({!Eio_unix.Resource.fd_opt}): a backend's own file yields at each read,
      and on io_uring a read of a file such as procfs's, which cannot be read
      without blocking, is punted to a kernel worker. Its writes are answered as
      write(2) answers one on a descriptor opened to read, and its sync, which
      waits on the device, is made on a system thread, as a backend's file of
      either kind answers them. A FIFO it opens to read is the root's. A file it
      opens to write is the root's own kind of file, and every other operation,
      a directory opened from it included, is the root's. An error is the root's
      in what it says: the operation, the path, the kind of error and its errno;
      the system call it names is the one made here, which may not be the
      backend's. The calls block the calling domain while they run, which on a
      local disk is microseconds; a filesystem whose calls can block for longer,
      such as a network mount, is better reached through [env]'s own root. *)
end
