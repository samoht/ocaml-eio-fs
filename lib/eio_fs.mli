(** In-memory {!Eio} resources.

    [Eio_fs] provides in-memory resources for {!Eio}: a filesystem ({!Fs}) that
    lives entirely in the process, a way to embed a directory tree into an OCaml
    module at compile time ({!Crunch}), and a fault-injecting wrapper
    ({!Chaos}). Each call to {!Fs.v}, {!Fs.load}, {!Crunch.load} or {!run} makes
    a filesystem of its own: two of them share no file. *)

(** Bounded reads that refuse a symbolic link at the final path component. *)
module Nofollow : sig
  type error = [ `Invalid of string | `Too_large ]
  type result = (Cstruct.t, error) Result.t

  val read_file :
    max_bytes:int ->
    validate:(Eio.File.Stat.t -> (unit, string) Result.t) ->
    _ Eio.Path.t ->
    result
  (** [read_file ~max_bytes ~validate path] opens [path] as
      [Eio.Path.open_in ~follow:false] does, validates the opened file's
      {!Eio.File.stat} with [validate], and reads through end-of-file with one
      byte of lookahead past [max_bytes]. Validation happens before any byte is
      read. The returned [Cstruct.t] belongs to the caller and can be
      overwritten after use.

      Prefix components keep ordinary {!Eio.Path} resolution and confinement;
      only the final component is refused when it is a symbolic link. Every
      backend that honours [~follow:false] gets the same refusal, and a wrapper
      such as {!Chaos} observes the one open.

      @raise Invalid_argument if [max_bytes] is negative or [max_int].
      @raise Eio.Io
        when the open or read fails, including when the final component is a
        symbolic link. *)

  val run :
    max_bytes:int ->
    validate:(Eio.File.Stat.t -> (unit, string) Result.t) ->
    stat:Eio.File.Stat.t ->
    read:(Cstruct.t -> int) ->
    result
  (** [run ~max_bytes ~validate ~stat ~read] validates [stat] before asking
      [read] for bytes and reads through end-of-file with one byte of lookahead
      past [max_bytes]. The buffer offered to [read] starts at [stat]'s size
      plus one byte and doubles toward [max_bytes + 1] only while the file keeps
      answering, so a read costs the file and not the bound. A rejected or
      partially read buffer, and each one outgrown, is overwritten before the
      function returns or raises. It is {!read_file}'s read, for a caller that
      opened the file another way.

      @raise Invalid_argument if [max_bytes] is negative or [max_int]. *)

  val with_regular :
    _ Eio.Path.t ->
    (Eio.File.ro_ty Eio.Resource.t -> Eio.File.Stat.t -> 'a) ->
    ('a, string) Stdlib.result
  (** [with_regular path f] is [f file stat], [file] the file at [path] opened
      as [Eio.Path.open_in ~follow:false] does and [stat] its validated
      descriptor stat, when [path] is a regular file of at most one link before
      opening and the opened regular file has at most one link. A file of no
      link is one whose last name a rename replaced: the stat of a path answers
      it when the rename lands between its lookup and its read of the
      attributes, and an opened descriptor remains readable. Otherwise it is
      [Error] saying what it is, [a symbolic link, not a regular file] or
      [a file of 2 links], and [f] is not called: the check before the open
      refuses what an open or a read could wait on for ever, a FIFO, or read
      without end, a device.

      @raise Eio.Io when the stat or the open fails, or as [f] raises. *)

  val read_at : _ Eio.File.ro -> offset:int -> int -> string
  (** [read_at file ~offset n] is the [n] bytes of [file] from byte [offset],
      fewer when it ends sooner, [""] when [offset] is at or past its end or [n]
      is not positive: a positional read of a file {!with_regular} opened, which
      moves no file position.

      @raise Invalid_argument if [offset] is negative.
      @raise Eio.Io when the read fails. *)

  val read :
    max_bytes:int -> _ Eio.Path.t -> (string option, error) Stdlib.result
  (** [read ~max_bytes path] is the bytes of the file at [path], opened as
      {!with_regular} opens it and read as {!run} reads it: [None] when nothing
      stands at [path], [`Invalid why] when {!with_regular} refuses what stands
      there, in its words, and [`Too_large] past [max_bytes] bytes.

      @raise Invalid_argument if [max_bytes] is negative or [max_int].
      @raise Eio.Io when the stat, the open or the read fails otherwise. *)
end

(** Helpers over standard {!Eio.Path} values. The lexical arithmetic on the
    strings those values carry (what a path's components are, and which
    spellings name one object) is {!Eio_fs_path}, in [eio-fs.path]. *)
module Path : sig
  val same_file : _ Eio.Path.t -> _ Eio.Path.t -> bool
  (** [same_file left right] is whether both paths exist and stat identifies
      them by the same device and inode. Symbolic links are followed; absent
      paths never match, including an absent path compared with itself.

      @raise Eio.Io for every filesystem failure other than absence. *)

  type usage = {
    allocated_bytes : int64;
    apparent_bytes : int64;
    files : int;
    latest_mtime : float;
  }
  (** What a tree costs in {!field-allocated_bytes} and {!field-apparent_bytes},
      how many {!field-files} carry it, and when one last changed. All come off
      one walk. *)

  val usage : ?max_fibers:int -> _ Eio.Path.t -> usage
  (** [usage path] measures [path] and all descendants without following
      symbolic links. {!field-allocated_bytes} is based on allocated 512-byte
      blocks, not apparent length, and both byte counts saturate at
      [Int64.max_int]; {!field-apparent_bytes} and {!field-files} count the
      regular files alone. The walk is breadth-first, at most [max_fibers]
      workers per level (default [32]).

      Filesystem errors are propagated, so a caller deciding whether to remove a
      tree fails closed.

      @raise Invalid_argument if [max_fibers] is not positive. *)

  val allocated : _ Eio.Path.t -> int64
  (** [allocated path] is the bytes [path] allocates itself, without following a
      symbolic link and without its descendants: a directory's own blocks, which
      {!usage} adds to its entries'. It is {!usage}'s {!field-allocated_bytes}
      reading of one entry.

      @raise Eio.Io when the stat fails. *)

  val iter :
    ?max_fibers:int ->
    ('a Eio.Path.t -> Eio.File.Stat.t -> unit) ->
    'a Eio.Path.t ->
    unit
  (** [iter f path] is [f p stat] for [path] and each of its descendants [p],
      with [stat] its one [Eio.Path.stat ~follow:false]: symbolic links are not
      followed. A directory's [f] runs before its entries are read. The walk is
      breadth-first, at most [max_fibers] workers per level (default [32]),
      {!usage}'s walk.

      Filesystem errors and those [f] raises are propagated, the walk's other
      workers cancelled.

      @raise Invalid_argument if [max_fibers] is not positive. *)

  val stats : ?max_fibers:int -> _ Eio.Path.t -> (string * Eio.File.Stat.t) list
  (** [stats path] is the native path and the stat of [path] and each of its
      descendants, as {!iter} reaches them, in no fixed order: one
      [Eio.Path.stat ~follow:false] each, a symbolic link never followed.

      @raise Eio.Io as {!iter} does. *)

  val head : _ Eio.Path.t -> int -> string
  (** [head file n] is the first [n] bytes of [file], all of it when it holds
      fewer, and [""] when [n] is not positive: a file of any size is read only
      as far as [n].

      @raise Eio.Io when [file] cannot be opened or read. *)

  val entries : _ Eio.Path.t -> string list
  (** [entries dir] is the names in the directory [dir], none where nothing
      stands at [dir].

      @raise Eio.Io when [dir] cannot be read for any other reason. *)

  val stat_opt : follow:bool -> _ Eio.Path.t -> Eio.File.Stat.t option
  (** [stat_opt ~follow path] is the stat of [path], {!Eio.Path.stat}'s, a
      symbolic link followed when [follow] is [true]; none where nothing stands
      at [path], a dangling link followed among them.

      @raise Eio.Io when [path] cannot be read for any other reason. *)

  val stats_of :
    follow:bool ->
    _ Eio.Path.t ->
    string list ->
    (string * Eio.File.Stat.t) list
  (** [stats_of ~follow dir names] is each of [names], an entry of [dir], with
      its {!stat_opt}, in the order of [names]: one that nothing stands at, gone
      since [dir] was listed, is left out.

      @raise Invalid_argument
        before any stat when a name is [""], ["."], [".."] or holds a [/], so no
        stat reaches outside [dir].
      @raise Eio.Io when an entry cannot be read for any other reason. *)

  val load_each : _ Eio.Path.t -> string list -> (string * string) list
  (** [load_each dir files] is each of [files], a path relative to [dir], with
      its text ({!Eio.Path.load}), in the order of [files]: one that nothing
      stands at is left out.

      @raise Invalid_argument
        before any file is read when a [file] has a segment that is [""], ["."]
        or [".."], an absolute one among them, so no read reaches outside [dir].
      @raise Eio.Io
        when a file cannot be read for any other reason, naming it; no file
        after it is read. *)

  val unlink_each : _ Eio.Path.t -> string list -> unit
  (** [unlink_each dir files] removes each of [files], a path relative to [dir],
      in the order of [files] ({!Eio.Path.unlink}): one that nothing stands at
      is as removed, and the directories that hold them stay.

      @raise Invalid_argument
        before any file is removed when a [file] has a segment that is [""],
        ["."] or [".."], an absolute one among them, so no unlink reaches
        outside [dir].
      @raise Eio.Io
        when a file cannot be removed for any other reason, naming it; the files
        after it stand. *)

  val entry_kinds : _ Eio.Path.t -> (string * Eio.File.Stat.kind) list
  (** [entry_kinds dir] is each of {!entries} with its kind, a symbolic link's
      own, sorted by name: the kind the listing gives (getdirentries(2)'s
      [d_type]), so a directory of [n] entries costs its listing and no stat,
      and {!stat_opt}'s for an entry the filesystem lists as [`Unknown], left
      out when it is gone since. None where nothing stands at [dir].

      @raise Eio.Io
        when [dir] or such an entry cannot be read for any other reason. *)

  val remove_empty :
    levels:int -> 'a Eio.Path.t -> (unit, 'a Eio.Path.t * exn) result
  (** [remove_empty ~levels dir] removes [dir] and the directories above it,
      [levels] in all, nearest first, while each is empty, as Git's files
      backend removes the directories a deleted ref leaves
      (refs/files-backend.c, [try_remove_empty_parents]): the first that holds
      anything, or is gone, ends it, and so does the root. It is [Error (d, e)]
      for the first [d] whose removal failed for any other reason, [e] the
      {!Eio.Io} it raised; [d] and the directories above it stay. A [levels] of
      [0] or less removes nothing. *)

  val save_each :
    create:Eio.Fs.create -> _ Eio.Path.t -> (string * string) list -> unit
  (** [save_each ~create dir files] saves each [(file, text)] of [files], in
      order, as the file [file] of [dir], as {!Eio.Path.save} [~create] does.

      @raise Invalid_argument
        before any file is saved when a [file] is [""], ["."], [".."] or holds a
        [/], so no file reaches outside [dir].
      @raise Eio.Io when a save fails; the files saved before it stay. *)

  val name : _ Eio.Path.t -> string
  (** [name path] is what [path] is called outside the program: its native
      spelling when the capability has one, and the rendering {!Eio.Path.pp}
      gives it when not. *)

  val pp_name : _ Eio.Path.t Fmt.t
  (** [pp_name] formats a path as {!name} spells it. *)

  val links : _ Eio.Path.t -> string -> (string * string) list option
  (** [links dir rel] is each symbolic link at or below [rel] in [dir], named by
      its path from [dir] (an entry [n] of a directory [rel] as [rel/n], a
      trailing slash of [rel] dropped) with its target, read and not followed,
      when [rel] is a symbolic link or a directory whose every entry is one or
      such a directory; [None] when [rel], or an entry below it, is anything
      else: a file, an empty directory, or nothing at all. The walk stops at the
      first such entry.

      @raise Eio.Io when a directory or a link of the walk cannot be read. *)

  val unshare : spare:'a Eio.Path.t -> 'a Eio.Path.t -> (unit, string) result
  (** [unshare ~spare path] replaces each regular file at or under [path] with
      more than one link by a copy of itself, so that a write to it reaches no
      other link: the copy is made beside [spare], at [spare] suffixed with a
      count, with the file's permissions, and renamed over the file. Symbolic
      links are not followed ({!iter}). [Error why] names the first file that
      cannot be copied apart and why; the files copied before it stay apart.

      Filesystem errors of the walk itself are propagated. *)
end

(** An in-memory filesystem for {!Eio}. *)
module Fs : sig
  val v : unit -> [ `Close | Eio.Fs.dir_ty ] Eio.Path.t
  (** [v ()] is the root of a fresh, empty in-memory filesystem. Closing this
      capability prevents further operations through its aliases. Directories
      already opened from it keep their own lifetimes. *)

  val load :
    ?filter:('a Eio.Path.t -> bool) ->
    'a Eio.Path.t ->
    [ `Close | Eio.Fs.dir_ty ] Eio.Path.t
  (** [load ~filter path] is the root of a new in-memory filesystem holding a
      copy of the directory tree at [path], under the same absolute path.
      [filter] is called on every path and the path is copied only if it returns
      [true] (defaults to [fun _ -> true]). *)

  val tree : depth:int -> _ Eio.Path.t Fmt.t
  (** [tree ~depth] formats a path as a [tree]-like listing [depth] levels deep:
      [depth = 1] is the path alone, and [depth <= 0] prints nothing. Symbolic
      links are shown as [name -> target] and are not followed. *)
end

(** Compile-time file embedding for the in-memory filesystem, in the style of
    ocaml-crunch. The [eio-fs-crunch] binary serializes a directory tree into an
    OCaml module of {!Crunch.entry} values; at runtime the generated module's
    [load ()] rebuilds the tree in a new in-memory filesystem. *)
module Crunch : sig
  (** The type for nodes of an embedded file tree. Paths are absolute within the
      image and use ["/"] as separator. *)
  type entry =
    | Dir of { path : string; perm : int }
    | File of { path : string; perm : int; contents : string }
    | Symlink of { path : string; target : string }

  type t = entry list
  (** The type for embedded file trees. Every directory precedes its children.
  *)

  val scan : _ Eio.Path.t -> t
  (** [scan dir] serializes the directory tree rooted at [dir]. The root is
      recorded as [Dir { path = "/"; _ }], entries follow in depth-first sorted
      order, and symbolic links are recorded without being followed.

      @raise Invalid_argument if [dir] is not a directory. *)

  val find : t -> string -> string option
  (** [find entries path] is the contents of the file at [path] in [entries], if
      there is one. [path] is absolute within the image, as {!scan} records it;
      a symbolic link is not followed. A program that embeds fixtures reads them
      with it and needs no filesystem. *)

  val load : t -> [ `Close | Eio.Fs.dir_ty ] Eio.Path.t
  (** [load entries] is the root of a new in-memory filesystem holding
      [entries], with their permissions and symbolic links. *)

  val source : t Fmt.t
  (** [source] prints a standalone OCaml module embedding the entries. The
      generated module exposes [entries : Eio_fs.Crunch.t] and
      [load : unit -> [ `Close | Eio.Fs.dir_ty ] Eio.Path.t]. *)

  val interface : string
  (** [interface] is the [.mli] file matching what {!source} prints: it declares
      the generated module's entry list and its loading function. *)
end

module Chaos = Chaos
(** An adversarial filesystem wrapper for fault-injection testing. *)

type stdenv = < fs : Eio.Fs.dir_ty Eio.Path.t ; cwd : Eio.Fs.dir_ty Eio.Path.t >
(** The type for the standard environment {!run} passes on: an in-memory
    filesystem and current directory. *)

val run : ?cwd:string -> (stdenv -> 'a) -> 'a
(** [run ~cwd fn] is [fn env], with [env] holding the root and the current
    directory of a new in-memory filesystem; the current directory is the
    absolute path [cwd] (defaults to ["/"]).

    {b Note.} This does not install an effect handler; wrap the call in
    something like [Eio_mock.Backend.run]. *)
