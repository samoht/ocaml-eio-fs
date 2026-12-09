(** POSIX helpers the library's modules share. *)

external is_darwin : unit -> bool = "caml_eio_fs_is_darwin"
(** [is_darwin ()] is [true] on macOS. *)

val retry_eintr : ('a -> unit) -> 'a -> unit
(** [retry_eintr f x] is [f x], called again for as long as it raises [EINTR].
*)
