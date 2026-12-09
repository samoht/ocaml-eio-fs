external is_darwin : unit -> bool = "caml_eio_fs_is_darwin"

let rec retry_eintr f fd =
  match f fd with
  | () -> ()
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> retry_eintr f fd
