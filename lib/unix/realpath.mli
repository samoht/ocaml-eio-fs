(** A name's symbolic links resolved beneath its directory capability, one
    component at a time: {!Eio_fs_unix.realpath}. *)

type Eio.Exn.Backend.t +=
  | Outside_capability of string
        (** A [".."] climbs past the capability's directory. *)

val resolve : 'a Eio.Path.t -> 'a Eio.Path.t
(** [resolve path] is {!Eio_fs_unix.realpath}. *)
