(** What {!Chaos}'s fault-injecting wrapper and its crash model ({!Chaos_crash})
    share. *)

type code = [ `Enoent | `Eacces | `Enospc | `Eio ]
(** POSIX-style error codes an injected fault can surface. *)

val code_name : code -> string
(** [code_name c] is [c]'s POSIX name, [ENOSPC] for [`Enospc]. *)

val backend : code -> string -> Eio.Exn.Backend.t
(** [backend c ctx] is the error an injected fault [c] at [ctx] carries. *)

val raise_open : code -> string -> 'a
(** [raise_open c path] raises the error an open of [path] refused with [c]
    raises: [Not_found], [Permission_denied], or an I/O error. *)

val raise_io : code -> string -> 'a
(** [raise_io c ctx] raises an I/O error with [c] at [ctx]. *)

val close_resource : _ Eio.Resource.t -> unit
(** [close_resource r] closes [r] where it has a close, and does nothing
    otherwise. *)

val rw_over :
  (module Eio.File.Pi.WRITE with type t = 's) ->
  's ->
  'a ->
  ('a, _) Eio.Resource.handler ->
  Eio.File.rw_ty Eio.Resource.t
(** [rw_over (module X) state bv bops] is the base file [bv], whose bindings are
    [bops], with [X]'s read, write, sync and close over [state] in front and
    {!Eio_fs_sync.File_sync} bound to [X]'s sync. *)

(** A base directory's provider and value, unpacked once. *)
type base_dir =
  | Base_dir : (module Eio.Fs.Pi.DIR with type t = 'a) * 'a -> base_dir

val remove_at : base_dir -> string -> unit
(** [remove_at d path] frees the name [path] in [d], whatever holds it: a
    directory is emptied and removed, anything else unlinked; a name already
    free is left as it is. *)
