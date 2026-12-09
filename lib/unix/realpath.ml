type Eio.Exn.Backend.t += Outside_capability of string

let () =
  Eio.Exn.Backend.register_pp (fun f -> function
    | Outside_capability path ->
        Fmt.pf f "Outside_capability %S" path;
        true
    | _ -> false)

(* Eio's own bound, and Linux's MAXSYMLINKS. *)
let max_links = 40

(* [name]'s segments, a trailing slash kept as a final ".": the name it ends
   is then not the last, so it must be a directory. *)
let segments name =
  let segs = List.filter (fun s -> s <> "") (String.split_on_char '/' name) in
  let n = String.length name in
  if n > 1 && name.[n - 1] = '/' then segs @ [ "." ] else segs

(* What an openat(O_DIRECTORY | O_NOFOLLOW) answers for a link, or for any
   file that is not a directory: ELOOP or ENOTDIR on Linux, ELOOP on Darwin,
   EMLINK on FreeBSD, EFTYPE on NetBSD. *)
let not_a_directory = function
  | Unix.ELOOP | ENOTDIR | EMLINK | EUNKNOWNERR _ -> true
  | _ -> false

exception Needs_root

(* A walk in progress: the directories opened beneath its base, innermost
   first, each with its name. Each is opened from the one before it and never
   through a link, and a ".." pops one rather than asking the kernel, whose
   ".." would follow a directory moved out of the capability meanwhile. *)
type walk = {
  name : string;
  root : Unix.file_descr option;
  mutable stack : (string * Unix.file_descr) list;
}

let pop w =
  match w.stack with
  | (_, fd) :: rest ->
      w.stack <- rest;
      Unix.close fd;
      true
  | [] -> false

let clear w =
  while pop w do
    ()
  done

let names w = List.rev_map fst w.stack

let outside w =
  raise (Eio.Fs.err (Eio.Fs.Permission_denied (Outside_capability w.name)))

let rec go w ~absolute ~base ~links = function
  | [] -> (absolute, names w)
  | "." :: rest -> go w ~absolute ~base ~links rest
  | ".." :: rest ->
      if pop w || absolute then go w ~absolute ~base ~links rest else outside w
  | seg :: rest -> (
      let here = match w.stack with (_, fd) :: _ -> fd | [] -> base in
      match At.open_dir_native here seg with
      | fd ->
          w.stack <- (seg, fd) :: w.stack;
          go w ~absolute ~base ~links rest
      | exception (Unix.Unix_error (code, _, _) as e) when not_a_directory code
        ->
          follow w ~absolute ~base ~links ~here ~error:e seg rest)

(* [seg] beneath [here] is no directory: a link continues the walk at its
   target, from [here] or from the capability's "/", and any other file ends
   it when it is the last segment. *)
and follow w ~absolute ~base ~links ~here ~error seg rest =
  match At.readlink_native here seg with
  | exception Unix.Unix_error (EINVAL, _, _) ->
      if rest = [] then (absolute, names w @ [ seg ]) else raise error
  | _ when links >= max_links ->
      raise (Unix.Unix_error (ELOOP, "realpath", w.name))
  | "" -> raise (Unix.Unix_error (ENOENT, "realpath", w.name))
  | target when Filename.is_relative target ->
      go w ~absolute ~base ~links:(links + 1) (segments target @ rest)
  | target -> (
      match w.root with
      | None -> raise Needs_root
      | Some root ->
          clear w;
          go w ~absolute:true ~base:root ~links:(links + 1)
            (segments target @ rest))

(* [name] walked from [base], the capability's directory, or its "/" when
   [absolute], on the calling thread: whether the answer is absolute, and its
   segments. [root] is the capability's "/" an absolute link target continues
   from: [Needs_root] when it is [None]. *)
let walk ~absolute ~base ~root name =
  let w = { name; root; stack = [] } in
  Fun.protect ~finally:(fun () -> clear w) @@ fun () ->
  go w ~absolute ~base ~links:0 (segments name)

let use_opt label fd fn =
  match fd with
  | None -> fn None
  | Some fd -> Eio_unix.Fd.use_exn label fd (fun fd -> fn (Some fd))

let resolve ((dir, name) as path) =
  let who = "Eio_fs_unix.realpath" in
  let absolute = not (Filename.is_relative name) in
  (* "/" is opened through the capability only when the walk needs it, and
     the capability refuses it as Eio.Path does. *)
  let attempt ~with_root =
    Eio.Switch.run @@ fun sw ->
    let root =
      if absolute || with_root then Some (At.held_dir ~sw ~who (dir, "/"))
      else None
    in
    let base =
      match root with
      | Some root when absolute -> root
      | _ -> At.held_dir ~sw ~who (dir, "")
    in
    At.eio_unix_errors @@ fun () ->
    Eio_unix.Fd.use_exn "realpath" base @@ fun base ->
    use_opt "realpath root" root @@ fun root ->
    Eio_unix.run_in_systhread ~label:"realpath" @@ fun () ->
    walk ~absolute ~base ~root name
  in
  match
    match attempt ~with_root:false with
    | answer -> answer
    | exception Needs_root -> attempt ~with_root:true
  with
  | true, names -> (dir, "/" ^ String.concat "/" names)
  | false, names -> (dir, String.concat "/" names)
  | exception (Eio.Io _ as ex) ->
      let bt = Printexc.get_raw_backtrace () in
      Eio.Exn.reraise_with_context ex bt "resolving %a" Eio.Path.pp path
