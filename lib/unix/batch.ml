let hops_at_once = 4

open At

type t =
  | Native of Eio_unix.Fd.t * Eio.Fs.dir_ty Eio.Path.t option
  | Portable of Eio.Fs.dir_ty Eio.Path.t * bool ref

(* A stacked directory handler may intercept operations on a native-backed
   path. Removing through the descriptor would bypass that handler. *)
let observes_removals (Eio.Resource.T (_, ops) as dir) =
  let count : type t. int -> t Eio.Resource.binding -> int =
   fun n -> function Eio.Resource.H (Eio.Fs.Pi.Dir, _) -> n + 1 | _ -> n
  in
  Option.is_some (Eio_fs.Chaos.base_dir dir)
  || List.fold_left count 0 (Eio.Resource.bindings ops) > 1

let v ~sw (dir : [> Eio.Fs.dir_ty ] Eio.Path.t) =
  let dir = (dir :> Eio.Fs.dir_ty Eio.Path.t) in
  let opened =
    match dir with
    | root, "" -> fst (Eio.Path.open_dir ~sw Eio.Path.(of_dir root / "."))
    | _ -> fst (Eio.Path.open_dir ~sw dir)
  in
  let file = Eio.Path.open_in ~sw (Eio.Path.of_dir (unwrapped_dir opened)) in
  let path = Eio.Path.of_dir (opened :> Eio.Fs.dir_ty Eio.Resource.t) in
  match Eio_unix.Resource.fd_opt file with
  | Some fd ->
      let observed = observes_removals (fst dir) || observes_removals opened in
      Native (fd, if observed then Some path else None)
  | None ->
      let live = ref true in
      Eio.Switch.on_release sw (fun () -> live := false);
      Portable (path, live)

type op =
  | Mkdir of { path : string; perm : int }
  | Create of { path : string; perm : int; contents : string }
  | Symlink of { path : string; target : string }
  | Unlink of { path : string; dir : bool }
  | Rename of { src : string; dst : string }
  | Link of { src : string; dst : string }
  | Lstat of string

type outcome = Done | Stat of Eio.File.Stat.t
type error = [ `Refused of string | `Unix of Unix.error * string * string ]

let pp_error ppf = function
  | `Refused reason -> Fmt.pf ppf "refused: %s" reason
  | `Unix (code, call, arg) ->
      Fmt.pf ppf "%s %s: %s" call arg (Unix.error_message code)

let hop_count = Atomic.make 0
let hops () = Atomic.get hop_count

let hop fn =
  Atomic.incr hop_count;
  Eio_unix.run_in_systhread ~label:"eio-fs-batch" fn

exception Refused of string

let fail_refused fmt = Fmt.kstr (fun reason -> raise (Refused reason)) fmt

(* The parent components and the last one, or a refusal for any path that
   could name something outside the root. *)
let split path =
  if String.equal path "" then fail_refused "empty path"
  else if Char.equal path.[0] '/' then fail_refused "%S is absolute" path
  else if String.contains path '\000' then
    fail_refused "%S holds a NUL byte" path
  else
    let parts = String.split_on_char '/' path in
    List.iter
      (function
        | "" -> fail_refused "%S has an empty component" path
        | ("." | "..") as c -> fail_refused "%S has a %s component" path c
        | _ -> ())
      parts;
    match List.rev parts with
    | leaf :: rev_parents -> (List.rev rev_parents, leaf)
    | [] -> fail_refused "empty path"

(* The directories one run has opened, by their path beneath the root. A
   rename or a directory removal may move or delete any of them, so either
   empties the table. *)
type run = {
  root : Unix.file_descr;
  dirs : (string, Unix.file_descr) Hashtbl.t;
}

let forget run =
  Hashtbl.iter (fun _ fd -> Unix.close fd) run.dirs;
  Hashtbl.reset run.dirs

(* [parent run path] is the directory holding [path]'s last component and
   that component, opened one component at a time with O_NOFOLLOW. *)
let parent run path =
  let parents, leaf = split path in
  let step (fd, prefix) name =
    let key = if String.equal prefix "" then name else prefix ^ "/" ^ name in
    match Hashtbl.find_opt run.dirs key with
    | Some fd -> (fd, key)
    | None -> (
        match open_dir_native fd name with
        | next ->
            Hashtbl.add run.dirs key next;
            (next, key)
        | exception
            (Unix.Unix_error ((Unix.ELOOP | Unix.ENOTDIR | Unix.EMLINK), _, _)
             as e) -> (
            match lstat_native fd name with
            | { mode; _ } when kind_of_mode (Int64.to_int mode) = `Symbolic_link
              ->
                fail_refused "%S is a symbolic link" key
            | _ | (exception Unix.Unix_error _) -> raise e))
  in
  let fd, _ = List.fold_left step (run.root, "") parents in
  (fd, leaf)

let perform run = function
  | Mkdir { path; perm } ->
      let dir, leaf = parent run path in
      mkdir_native dir leaf perm;
      Done
  | Create { path; perm; contents } ->
      let dir, leaf = parent run path in
      put_native dir leaf perm contents;
      Done
  | Symlink { path; target } ->
      let dir, leaf = parent run path in
      symlink_native target dir leaf;
      Done
  | Unlink { path; dir = is_dir } ->
      let dir, leaf = parent run path in
      unlink_native dir leaf is_dir;
      if is_dir then forget run;
      Done
  | Rename { src; dst } ->
      let src_dir, src_leaf = parent run src in
      let dst_dir, dst_leaf = parent run dst in
      rename_native src_dir src_leaf dst_dir dst_leaf;
      forget run;
      Done
  | Link { src; dst } ->
      let src_dir, src_leaf = parent run src in
      let dst_dir, dst_leaf = parent run dst in
      link_native src_dir src_leaf dst_dir dst_leaf;
      Done
  | Lstat path ->
      let dir, leaf = parent run path in
      Stat (stat_of_raw (lstat_native dir leaf))

let attempt run op =
  match perform run op with
  | outcome -> Ok outcome
  | exception Refused reason -> Error (`Refused reason)
  | exception Unix.Unix_error (code, call, arg) ->
      Error (`Unix (code, call, arg))

type Eio.Exn.Backend.t += Unsafe_parent of string

let () =
  Eio.Exn.Backend.register_pp (fun f -> function
    | Unsafe_parent reason ->
        Fmt.string f reason;
        true
    | _ -> false)

let denied reason =
  raise (Eio.Fs.err (Eio.Fs.Permission_denied (Unsafe_parent reason)))

let components path =
  match split path with
  | parts -> parts
  | exception Refused reason -> denied reason

let rec with_descendants path (dir : Eio.Fs.dir_ty Eio.Path.t) names fn =
  match names with
  | [] -> fn dir
  | name :: rest ->
      let next = Eio.Path.(dir / name) in
      let before = Eio.Path.stat ~follow:false next in
      if before.kind <> `Directory then
        Fmt.kstr denied "%S has a non-directory component %S" path name;
      Eio.Path.with_open_dir next (fun held ->
          let after = Eio.Path.stat ~follow:false held in
          if
            not
              (Int64.equal before.dev after.dev
              && Int64.equal before.ino after.ino
              && after.kind = `Directory)
          then Fmt.kstr denied "%S changed while opening %S" path name;
          with_descendants path (held :> Eio.Fs.dir_ty Eio.Path.t) rest fn)

let with_directory (input : _ Eio.Path.t) fn =
  let root, path = (input :> Eio.Fs.dir_ty Eio.Path.t) in
  let parents, name = components path in
  with_descendants path (Eio.Path.of_dir root) (parents @ [ name ]) fn

let with_parent (input : _ Eio.Path.t) fn =
  let root, path = (input :> Eio.Fs.dir_ty Eio.Path.t) in
  let parents, leaf = components path in
  match parents with
  | [] ->
      Eio.Path.with_open_dir
        Eio.Path.(of_dir root / ".")
        (fun held -> fn Eio.Path.((held :> Eio.Fs.dir_ty Eio.Path.t) / leaf))
  | _ ->
      with_descendants path (Eio.Path.of_dir root) parents (fun held ->
          fn Eio.Path.(held / leaf))

let portable root = function
  | Mkdir { path; perm } ->
      with_parent Eio.Path.(root / path) (Eio.Path.mkdir ~perm);
      Done
  | Create { path; perm; contents } ->
      with_parent
        Eio.Path.(root / path)
        (fun p ->
          Eio.Path.save ~follow:false ~create:(`Exclusive perm) p contents);
      Done
  | Symlink { path; target } ->
      with_parent Eio.Path.(root / path) (Eio.Path.symlink ~link_to:target);
      Done
  | Unlink { path; dir } ->
      with_parent
        Eio.Path.(root / path)
        (fun p ->
          if dir then Eio.Path.rmdir p
          else if Eio.Path.kind ~follow:false p = `Directory then
            raise (Unix.Unix_error (Unix.EISDIR, "unlink", path))
          else Eio.Path.unlink p);
      Done
  | Rename { src; dst } ->
      with_parent
        Eio.Path.(root / src)
        (fun src -> with_parent Eio.Path.(root / dst) (Eio.Path.rename src));
      Done
  | Link _ -> fail_refused "hard links require a native directory"
  | Lstat path ->
      with_parent
        Eio.Path.(root / path)
        (fun p -> Stat (Eio.Path.stat ~follow:false p))

let portable_attempt root op =
  match portable root op with
  | outcome -> Ok outcome
  | exception Refused reason -> Error (`Refused reason)
  | exception Unix.Unix_error (code, call, arg) ->
      Error (`Unix (code, call, arg))
  | exception Eio.Io (Eio.Fs.E (Eio.Fs.Already_exists _), _) ->
      Error (`Unix (Unix.EEXIST, "batch", ""))
  | exception Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) ->
      Error (`Unix (Unix.ENOENT, "batch", ""))
  | exception Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied _), _) ->
      Error (`Unix (Unix.EACCES, "batch", ""))
  | exception Eio.Io (err, _) ->
      Error (`Refused (Fmt.str "%a" Eio.Exn.pp_err err))

let native_run name fd fn =
  Eio_unix.Fd.use_exn name fd @@ fun root ->
  hop @@ fun () ->
  let run = { root; dirs = Hashtbl.create 16 } in
  Fun.protect ~finally:(fun () -> forget run) (fun () -> fn run)

let run t ops =
  match (t, ops) with
  | _, [] -> []
  | Portable (_, live), _ when not !live ->
      invalid_arg "Eio_fs_unix.Batch.run: switch finished"
  | Portable (root, _), ops -> List.map (portable_attempt root) ops
  | Native (fd, _), ops ->
      native_run "Eio_fs_unix.Batch.run" fd @@ fun run ->
      List.rev (List.fold_left (fun acc op -> attempt run op :: acc) [] ops)

type removal = Leaf | Empty_dir

type removals = {
  completed : bool list;
  failed : (string * Eio.Exn.err) option;
}

let remove_at how ~unlink ~is_dir =
  match unlink () with
  | () -> true
  | exception Eio.Io _ when how = Empty_dir -> false
  | exception Eio.Io (Eio.Fs.E (Not_found _), _) -> false
  | exception (Eio.Io _ as e) ->
      if try is_dir () with Eio.Io _ -> false then false else raise e

let removal_parent fn =
  match fn () with
  | parent -> Some parent
  | exception Refused _ -> None
  | exception Eio.Io (Eio.Fs.E (Not_found _ | Permission_denied _), _) -> None

let remove_native run (path, how) =
  match
    removal_parent (fun () ->
        match parent run path with
        | held -> held
        | exception Unix.Unix_error (Unix.ENOTDIR, _, _) ->
            fail_refused "%S has a non-directory parent" path
        | exception Unix.Unix_error (code, call, arg) ->
            raise (Eio_unix.Err.v code call arg))
  with
  | None -> false
  | Some (dir, name) ->
      let is_dir () =
        eio_unix_errors @@ fun () ->
        kind_of_mode (Int64.to_int (lstat_native dir name).mode) = `Directory
      in
      let unlink () =
        eio_unix_errors @@ fun () -> unlink_native dir name (how = Empty_dir)
      in
      let removed = remove_at how ~unlink ~is_dir in
      if removed && how = Empty_dir then forget run;
      removed

let remove_portable root (path, how) =
  let leaf =
    removal_parent @@ fun () ->
    with_parent Eio.Path.(root / path) @@ fun p ->
    let unlink () =
      match how with Empty_dir -> Eio.Path.rmdir p | Leaf -> Eio.Path.unlink p
    in
    let is_dir () = Eio.Path.kind ~follow:false p = `Directory in
    match remove_at how ~unlink ~is_dir with
    | removed -> Ok removed
    | exception (Eio.Io _ as e) -> Error e
  in
  match leaf with None -> false | Some (Ok b) -> b | Some (Error e) -> raise e

let remove_all remove paths =
  let rec go done_ = function
    | [] -> { completed = List.rev done_; failed = None }
    | ((path, _) as next) :: rest -> (
        match remove next with
        | removed -> go (removed :: done_) rest
        | exception Eio.Io (err, _) ->
            { completed = List.rev done_; failed = Some (path, err) })
  in
  go [] paths

let remove t paths =
  match (t, paths) with
  | _, [] -> { completed = []; failed = None }
  | Portable (_, live), _ when not !live ->
      invalid_arg "Eio_fs_unix.Batch.remove: switch finished"
  | Portable (root, _), paths -> remove_all (remove_portable root) paths
  | Native (fd, Some root), paths ->
      Eio_unix.Fd.use_exn "Eio_fs_unix.Batch.remove" fd (fun _ ->
          remove_all (remove_portable root) paths)
  | Native (fd, None), paths ->
      native_run "Eio_fs_unix.Batch.remove" fd @@ fun run ->
      remove_all (remove_native run) paths

(* The fewest paths a hop of a sweep states: below it, a hop of its own
   costs more than it overlaps. *)
let sweep_run = 500

let lstats t paths =
  let per =
    max sweep_run ((List.length paths + hops_at_once - 1) / hops_at_once)
  in
  let rec cut acc k cur = function
    | [] -> List.rev (if cur = [] then acc else List.rev cur :: acc)
    | p :: rest when k = per -> cut (List.rev cur :: acc) 1 [ Lstat p ] rest
    | p :: rest -> cut acc (k + 1) (Lstat p :: cur) rest
  in
  List.concat (Eio.Fiber.List.map (run t) (cut [] 0 [] paths))
