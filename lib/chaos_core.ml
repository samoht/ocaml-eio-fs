(* What the fault-injecting directory wrapper and its crash model share: the
   error codes a fault surfaces, a wrapped file carrying its base's bindings,
   the boxed base directory and the removal of a name. *)

open! Hermetic
open Eio.Std

type code = [ `Enoent | `Eacces | `Enospc | `Eio ]

let code_name = function
  | `Enoent -> "ENOENT"
  | `Eacces -> "EACCES"
  | `Enospc -> "ENOSPC"
  | `Eio -> "EIO"

(* Faults surface as ordinary [Eio.Io] exceptions so consumers cannot tell a
   real backend failure from an injected one. *)
type Eio.Exn.Backend.t += Chaos of string

let () =
  Eio.Exn.Backend.register_pp (fun ppf -> function
    | Chaos s ->
        Fmt.pf ppf "chaos:%s" s;
        true
    | _ -> false)

let backend code ctx = Fmt.kstr (fun s -> Chaos s) "%s %s" (code_name code) ctx

let raise_open code path =
  match code with
  | `Enoent -> raise (Eio.Fs.err (Eio.Fs.Not_found (backend `Enoent path)))
  | `Eacces ->
      raise (Eio.Fs.err (Eio.Fs.Permission_denied (backend `Eacces path)))
  | (`Enospc | `Eio) as c -> raise (Eio.Exn.create (Eio.Exn.X (backend c path)))

let raise_io code ctx = raise (Eio.Exn.create (Eio.Exn.X (backend code ctx)))

let close_resource r =
  let (Eio.Resource.T (v, ops)) = r in
  match Eio.Resource.get_opt ops Eio.Resource.Close with
  | Some close -> close v
  | None -> ()

(* {2 What a wrapped file carries over}

   A wrapped file keeps the base's value with the wrapper's read, write, sync
   and close in front, so what stays reachable is what the base offers and the
   wrapper has no answer for -- over a real directory the Unix descriptor, over
   the in-memory backend nothing. A carried descriptor is not a second way past
   the wrapper, so the wrapper also registers [Eio_fs_sync.File_sync], bound to
   its own sync. A caller that wants the platform's strongest file barrier asks
   that registration first and only reaches for the descriptor when a backend
   declares none, which is how a barrier issued through [Eio_fs_sync.sync_file]
   reaches the wrapper rather than going around it.

   Only a file opened read-write carries anything over. [Eio.File.Pi.rw]
   implements every interface that reads, writes, syncs or closes the file, so
   none of the base's own stays reachable behind it; [Eio.File.Pi.ro]
   implements no write, so the base's write would stay reachable behind a
   read-only wrapper, and a file opened for reading is re-boxed whole
   instead. *)
let rw_over (type a s) (module X : Eio.File.Pi.WRITE with type t = s)
    (state : s) (bv : a) (bops : (a, _) Eio.Resource.handler) : Eio.File.rw_ty r
    =
  let module Over = struct
    type t = a

    let read_methods = []
    let single_read _ buf = X.single_read state buf
    let pread _ ~file_offset bufs = X.pread state ~file_offset bufs
    let stat _ = X.stat state
    let seek _ off cmd = X.seek state off cmd
    let close _ = X.close state
    let single_write _ bufs = X.single_write state bufs
    let copy _ ~src = X.copy state ~src
    let pwrite _ ~file_offset bufs = X.pwrite state ~file_offset bufs
    let sync _ = X.sync state
    let truncate _ len = X.truncate state len
  end in
  Eio.Resource.T
    ( bv,
      Eio.Resource.handler
        (Eio.Resource.bindings (Eio.File.Pi.rw (module Over))
        @ [ Eio.Resource.H (Eio_fs_sync.File_sync, fun _ -> X.sync state) ]
        @ Eio.Resource.bindings bops) )

(* The base directory provider and value, unpacked once and boxed so the wrapper
   methods can call through without re-resolving the interface. *)
type base_dir =
  | Base_dir : (module Eio.Fs.Pi.DIR with type t = 'a) * 'a -> base_dir

(* Free the name at [path], whatever holds it. A directory is emptied first and
   removed with [rmdir]; anything else is unlinked. Both wrappers that free a
   name go through here. *)
let rec remove_at (Base_dir ((module B), bv) as owner) path =
  match B.stat bv ~follow:false path with
  | exception Eio.Io _ -> ()
  | { kind = `Directory; _ } -> (
      let rec clear () =
        match B.read_dir bv path with
        | [] -> ()
        | names ->
            List.iter
              (fun name ->
                let child = Eio_fs_path.append path name in
                remove_at owner child)
              names;
            clear ()
      in
      clear ();
      if not (String.equal path "") then
        (* A deliberately adversarial in-memory tree may retain hidden
           bookkeeping entries after a chain of directory renames. The
           namespace entry is still safe to discard; real filesystems take the
           normal [rmdir] path. *)
        try B.rmdir bv path with Eio.Io _ -> B.unlink bv path)
  | _ -> B.unlink bv path
