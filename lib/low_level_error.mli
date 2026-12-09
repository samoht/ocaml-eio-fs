(** Errors of the in-memory filesystem backend. *)

val not_found : string -> 'a
(** [not_found path] raises the backend's missing-path error. *)

val already_exists : string -> 'a
(** [already_exists path] raises its existing-path error. *)

val permission_denied : string -> 'a
(** [permission_denied path] raises its access error. *)

val badf : unit -> 'a
(** [badf ()] raises its closed-descriptor error. *)

val err : string -> 'a
(** [err why] raises its backend error carrying [why]. *)
