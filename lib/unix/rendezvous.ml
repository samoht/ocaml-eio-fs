open Lock

let name_of path =
  match Eio.Path.native path with
  | Some native -> native
  | None -> Fmt.str "%a" Eio.Path.pp path

(* A backend-free component takes its critical section as an
   [Eio_fs_sync.Lock.t]; this is that section over a rendezvous of this
   filesystem's. Everything [with_lock] raises before the body begins becomes
   [Eio_fs_sync.Lock.Unavailable]; what the body raises travels out untouched. *)
module Enter = struct
  (* The rendezvous is captured in the closure, keeping the section
     polymorphic in its result. *)
  type t = { enter : 'a. (unit -> 'a) -> 'a }

  let use t f = t.enter f
end

module Section = Eio_fs_sync.Lock.Make (Enter)

let fail_unavailable fmt =
  Fmt.kstr (fun m -> raise (Eio_fs_sync.Lock.Unavailable m)) fmt

let enter_lock ?block ?create ?contents path f =
  let began = ref false in
  let section () =
    began := true;
    f ()
  in
  match with_lock ?block ?create ?contents path section with
  | answer -> answer
  | exception Lock_unavailable refusal when not !began ->
      fail_unavailable "%a" pp_refusal refusal
  | exception
      Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied (Not_a_lock_file name)), _)
    when not !began ->
      fail_unavailable "%s is not the lock's own regular file" name
  | exception (Eio.Io _ as e) when not !began ->
      fail_unavailable "%s cannot be locked: %s" (name_of path)
        (Printexc.to_string e)
  | exception Unix.Unix_error (e, _, _) when not !began ->
      fail_unavailable "%s cannot be locked: %s" (name_of path)
        (Unix.error_message e)
  | exception Invalid_argument m when not !began -> fail_unavailable "%s" m

let section ?block ?create ?contents path =
  Section.v
    { Enter.enter = (fun f -> enter_lock ?block ?create ?contents path f) }
