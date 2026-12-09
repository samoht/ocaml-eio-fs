(** A symbolic link published beneath a parent held open, each parent component
    opened without following a link. *)

type t
type publication = Created | Present

val with_parent :
  ?mkdir:int ->
  root:_ Eio.Path.t ->
  path:string ->
  (t -> ('a, string) result) ->
  ('a, string) result
(** [with_parent ~root ~path fn] opens each parent component of [path] beneath
    [root] with [O_DIRECTORY | O_NOFOLLOW], then calls [fn] with the held parent
    and final basename. [path] must be canonical and relative, with no empty,
    dot, dot-dot or NUL components. [mkdir] permits missing parents to be
    created with the given mode, subject to the process umask. Created parents
    survive a later refusal.

    The handle is closed when [fn] returns and must not escape its scope. A
    renamed parent remains the held directory; this does not promise that its
    original textual path still names it. [root] is the caller's chosen
    capability, resolved once before descending. *)

val publish : t -> target:string -> (publication, string) result
(** [publish parent ~target] atomically creates an absent symbolic link using
    [symlinkat]. An existing link holding exactly [target] is observed as
    {!constructor-Present}; no filesystem immutability is implied. Every other
    existing entry is refused without replacing it. Errors name the original
    path and the action needed to retry. *)

type regular = { content : string; perm : int }
(** The type for a regular file read: its bytes and its permission bits, both
    from the one descriptor. *)

val read_regular : ?max_bytes:int -> t -> (regular option, string) result
(** [read_regular parent] opens the final entry beneath the held parent with
    [O_NOFOLLOW] and reads from that descriptor its bytes and, by [fstat], its
    permission bits. [None] means the final entry is absent. A symbolic link or
    another non-regular entry refuses; a file that exceeds [max_bytes] or grows
    beyond its size at open also refuses. The default is [max_int]. The
    enclosing {!val-with_parent} refuses symbolic links at every parent
    component. *)
