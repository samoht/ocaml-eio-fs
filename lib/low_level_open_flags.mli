(** Flags of the in-memory filesystem open operation. *)

val o_rdonly : int
(** [o_rdonly] opens for reading. *)

val o_rdwr : int
(** [o_rdwr] opens for reading and writing. *)

val o_append : int
(** [o_append] positions writes at the end of the file. *)

val o_creat : int
(** [o_creat] creates the file when it is missing. *)

val o_directory : int
(** [o_directory] requires the opened resource to be a directory. *)

val o_excl : int
(** [o_excl] fails creation when the path already exists. *)

val o_nofollow : int
(** [o_nofollow] refuses a symbolic link at the final path component. *)

val o_trunc : int
(** [o_trunc] truncates an existing file. *)

val empty : int
(** [empty] is the empty flag set. *)

val ( + ) : int -> int -> int
(** [f0 + f1] is the union of the flag sets [f0] and [f1]. *)

val mem : int -> int -> bool
(** [mem flag flags] checks whether [flags] contains [flag]. *)
