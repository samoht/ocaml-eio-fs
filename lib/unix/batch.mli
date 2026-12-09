(** Confined directory operations, many to one system-thread hop.

    {!Eio.Path} makes one system-thread hop per operation, which dominates the
    cost of writing a large tree of small files. A batch runs a list of
    operations beneath one directory in a single hop and answers each one
    separately.

    Every path is relative to the batch's directory. Native directories resolve
    one component at a time with [openat(O_DIRECTORY | O_NOFOLLOW)], as
    [eio_posix] resolves a path where the kernel has no [RESOLVE_BENEATH]. The
    confinement is stricter than {!Eio.Path}'s: an absolute path, an empty, [.]
    or [..] component, a NUL byte, or a symbolic link before the last component
    is refused, never followed, so no operation reaches outside the directory.
    Descriptorless backends hold each Eio parent capability and verify its
    identity before descending. The last component is never followed either. The
    directories a run opens are held for the run only. *)

val with_parent : _ Eio.Path.t -> (Eio.Fs.dir_ty Eio.Path.t -> 'a) -> 'a
(** [with_parent path fn] calls [fn] with the final leaf of [path] beneath
    borrowed non-symlink parent capabilities. The observed and opened directory
    identities must agree. Renaming a held parent cannot redirect the leaf. The
    callback's result or exception passes through unchanged. Borrowed parents
    are released on either exit; the caller's root remains usable. A final
    symbolic link remains the final leaf.

    @raise Eio.Io
      with {!Eio.Fs.Permission_denied} for invalid path components, a
      non-directory parent or an identity mismatch; with {!Eio.Fs.Not_found} for
      a missing parent. The leaf must not be used after [fn] returns. *)

val with_directory : _ Eio.Path.t -> (Eio.Fs.dir_ty Eio.Path.t -> 'a) -> 'a
(** [with_directory path fn] holds the named directory itself beneath its
    borrowed parent capabilities. Each component, including the last, must name
    a directory of the identity opened. Renaming a held directory cannot
    redirect it. The capability is live only inside [fn]. Refusals are as for
    {!with_parent}. *)

type t
(** The type for a directory that batches run beneath. *)

val v : sw:Eio.Switch.t -> _ Eio.Path.t -> t
(** [v ~sw dir] opens [dir], resolved by {!Eio.Path}'s own confinement, and
    holds it until [sw] finishes. A wrapper such as {!Eio_fs.Chaos} observes the
    open and the batch then runs beneath the directory it wraps. An already-open
    directory is held through its dot entry, without an empty open pathname.
    Descriptorless backends use Eio operations through held parent capabilities.

    @raise Eio.Io when [dir] cannot be opened as a directory. *)

type op =
  | Mkdir of { path : string; perm : int }
      (** [mkdirat(2)] with [perm], subject to the umask. *)
  | Create of { path : string; perm : int; contents : string }
      (** [openat(2)] with [O_CREAT | O_EXCL | O_NOFOLLOW], every byte of
          [contents] written, then [fchmod(2)] to [perm], so the umask does not
          apply. A failed write leaves the file holding what was written. *)
  | Symlink of { path : string; target : string }
      (** [symlinkat(2)]; [target] is stored as given and never resolved. *)
  | Unlink of { path : string; dir : bool }
      (** [unlinkat(2)], with [AT_REMOVEDIR] iff [dir]. *)
  | Rename of { src : string; dst : string }
      (** [renameat(2)]; both paths are confined. *)
  | Link of { src : string; dst : string }
      (** [linkat(2)] making [dst] a second name for [src]; both paths are
          confined, and a symbolic link at [src] is linked itself, never
          followed. Descriptorless backends refuse hard links. *)
  | Lstat of string  (** [fstatat(2)] with [AT_SYMLINK_NOFOLLOW]. *)

type outcome = Done | Stat of Eio.File.Stat.t

type error =
  [ `Refused of string
    (** The path names nothing beneath the directory; the string says why. *)
  | `Unix of Unix.error * string * string
    (** The system call failed: its error, its name and its argument. *) ]

val pp_error : error Fmt.t
(** [pp_error] formats an error for logs and test failures. *)

val run : t -> op list -> (outcome, error) result list
(** [run t ops] performs [ops] in order, in one system-thread hop, and is their
    results in the same order. An operation that fails does not stop the ones
    after it.

    @raise Invalid_argument if [t]'s switch has finished. *)

(** The kind of leaf to remove. *)
type removal =
  | Leaf  (** Unlink a non-directory entry. *)
  | Empty_dir
      (** Remove a directory only if empty and ignore filesystem failures at
          that leaf. *)

type removals = {
  completed : bool list;
      (** One value for each path handled, [true] only if it was removed. *)
  failed : (string * Eio.Exn.err) option;
      (** The first path with a filesystem error, and its error. *)
}

val remove : t -> (string * removal) list -> removals
(** [remove t paths] attempts the paths in order in one system-thread hop on a
    native directory. Stacked directory handlers retain their operations.
    Missing leaves, a directory at {!constructor-Leaf}, and an invalid, missing,
    or refused parent are no-ops. It stops at the first other filesystem error
    and returns the outcomes of every earlier attempt. Nothing after the error
    is tried. Paths and held parents obey the same confinement as {!run}.

    @raise Invalid_argument if [t]'s switch has finished. *)

val lstats : t -> string list -> (outcome, error) result list
(** [lstats t paths] is [run t] of an {!Lstat} of each of [paths], in order,
    with [paths] cut into consecutive runs, at most four and none of fewer than
    500 paths but the last, whose hops run at once as
    {!Eio_fs_unix.remove_tree}'s do: one hop states a tree's entries one after
    the other, and so waits on each entry's metadata in turn when the volume has
    to read it.

    @raise Invalid_argument if [t]'s switch has finished. *)

val hops_at_once : int
(** [hops_at_once] is how many hops {!lstats} and {!Eio_fs_unix.remove_tree} run
    at once: four make most of the gain in a tree's time, and eight spend half
    as much system time again on the volume's locks. *)

val hops : unit -> int
(** [hops ()] is how many system-thread hops this module has made since the
    program started. *)
