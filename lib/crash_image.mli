(** Byte images used by the crash durability model. *)

val copy_cs : Cstruct.t -> Cstruct.t
(** [copy_cs bytes] owns an independent copy of [bytes]. *)

val capture : Cstruct.t list -> int -> Cstruct.t
(** [capture buffers length] owns the first [length] bytes offered. *)

val shuffle : Random.State.t -> 'a list -> 'a list
(** [shuffle rng values] permutes [values] using the seeded generator. *)

val read_all : Eio.File.ro_ty Eio.Resource.t -> Cstruct.t
(** [read_all file] reads the byte image through EOF, including growth. *)

(** A byte update to a durable image. *)
type change = Write of { offset : int; data : Cstruct.t } | Truncate of int

val apply : Cstruct.t -> change -> Cstruct.t
(** [apply image change] applies one journaled byte update. *)
