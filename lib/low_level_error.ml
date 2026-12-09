open! Hermetic

type Eio.Exn.Backend.t += Eio_fs of string

let () =
  let pp_eio_mem ppf = function
    | Eio_fs "" ->
        Fmt.pf ppf "eio-mem";
        true
    | Eio_fs s ->
        Fmt.pf ppf "eio-mem:%s" s;
        true
    | _ -> false
  in
  Eio.Exn.Backend.register_pp pp_eio_mem

let not_found path =
  let exn = Eio.Exn.create Eio.Fs.(E (Not_found (Eio_fs path))) in
  raise exn

let already_exists path =
  let exn = Eio.Exn.create Eio.Fs.(E (Already_exists (Eio_fs path))) in
  raise exn

let permission_denied path =
  let exn = Eio.Exn.create Eio.Fs.(E (Permission_denied (Eio_fs path))) in
  raise exn

let badf () =
  let exn = Eio.Exn.create (Eio.Exn.X (Eio_fs "Bad file descriptor")) in
  raise exn

let err ctx =
  let exn = Eio.Exn.create (Eio.Exn.X (Eio_fs ctx)) in
  raise exn
