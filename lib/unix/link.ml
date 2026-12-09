type t = {
  parent : Eio_unix.Fd.t;
  sw : Eio.Switch.t;
  name : string;
  path : string;
}

type publication = Created | Present

let err_refused path reason =
  Fmt.kstr
    (fun message -> Error message)
    "cannot publish symbolic link %s: %s; repair or remove the conflicting \
     entry before retrying"
    path reason

(* [call label fd fn] is [fn] on the raw descriptor of [fd], off the calling
   fiber's thread: any backend runs it, none sees its system call. *)
let call label fd fn =
  Eio_unix.Fd.use_exn label fd @@ fun fd ->
  Eio_unix.run_in_systhread ~label @@ fun () -> fn fd

let components path =
  if Eio_fs_path.is_abs path then Error "expected a relative path"
  else
    match Eio_fs_path.canonical ("/" ^ path) with
    | Ok parts -> Ok parts
    | Error _ -> Error "expected a non-empty canonical path without NUL"

let with_parent ?mkdir ~root ~path fn =
  let original = Eio_fs.Path.name Eio.Path.(root / path) in
  match components path with
  | Error reason -> err_refused original reason
  | Ok components -> (
      Eio.Switch.run @@ fun sw ->
      let open_parent () =
        let directory = Eio.Path.open_dir ~sw root in
        let file = Eio.Path.open_in ~sw directory in
        let descriptor =
          match Eio_unix.Resource.fd_opt file with
          | Some fd -> fd
          | None ->
              invalid_arg
                "Eio_fs_unix.Link.with_parent: native directory required"
        in
        let rec descend fd = function
          | [] -> assert false
          | [ name ] -> { parent = fd; sw; name; path = original }
          | name :: rest ->
              let open_component () =
                call "eio-fs-link-openat" fd (fun fd ->
                    At.open_dir_native fd name)
                |> Eio_unix.Fd.of_unix ~sw ~close_unix:true
              in
              let next =
                match open_component () with
                | opened -> opened
                | exception Unix.Unix_error (Unix.ENOENT, _, _) -> (
                    match mkdir with
                    | None ->
                        raise (Unix.Unix_error (Unix.ENOENT, "openat", name))
                    | Some mode ->
                        (try
                           call "eio-fs-link-mkdirat" fd (fun fd ->
                               At.mkdir_native fd name mode)
                         with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
                        open_component ())
              in
              descend next rest
        in
        descend descriptor components
      in
      let opened =
        match open_parent () with
        | handle -> Ok handle
        | exception Unix.Unix_error (code, operation, argument) ->
            err_refused original
              (Fmt.str "%s %s: %s" operation argument (Unix.error_message code))
        | exception (Eio.Io _ as ex) ->
            err_refused original (Printexc.to_string ex)
      in
      match opened with Error _ as error -> error | Ok handle -> fn handle)

let publish t ~target =
  let existing () =
    let stat =
      call "eio-fs-link-fstatat" t.parent (fun fd -> At.lstat_native fd t.name)
    in
    match At.kind_of_mode (Int64.to_int stat.mode) with
    | `Symbolic_link ->
        let held =
          call "eio-fs-link-readlinkat" t.parent (fun fd ->
              At.readlink_native fd t.name)
        in
        if String.equal held target then Ok Present
        else
          err_refused t.path
            (Fmt.str "symbolic link points at %S, expected %S" held target)
    | `Regular_file -> err_refused t.path "regular file already exists"
    | `Directory -> err_refused t.path "directory already exists"
    | _ -> err_refused t.path "foreign filesystem entry already exists"
  in
  if String.equal target "" || String.contains target '\000' then
    err_refused t.path "target must be non-empty and contain no NUL"
  else
    match
      match
        call "eio-fs-link-symlinkat" t.parent (fun fd ->
            At.symlink_native target fd t.name)
      with
      | () -> Ok Created
      | exception Unix.Unix_error (Unix.EEXIST, _, _) -> existing ()
    with
    | result -> result
    | exception Unix.Unix_error (code, operation, argument) ->
        err_refused t.path
          (Fmt.str "%s %s: %s" operation argument (Unix.error_message code))
    | exception (Eio.Io _ as ex) -> err_refused t.path (Printexc.to_string ex)

type regular = { content : string; perm : int }

let read_regular ?(max_bytes = max_int) t =
  let err_read fmt = Fmt.kstr (fun message -> Error message) fmt in
  let opened =
    match
      call "eio-fs-link-openat" t.parent (fun fd ->
          At.open_file_native fd t.name)
    with
    | fd -> Ok (Some (Eio_unix.File.import_ro ~sw:t.sw ~close_unix:true fd))
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> Ok None
    | exception Unix.Unix_error (code, operation, argument) ->
        err_read "%s: %s %s: %s" t.path operation argument
          (Unix.error_message code)
    | exception (Eio.Io _ as ex) ->
        err_read "%s: %s" t.path (Printexc.to_string ex)
  in
  match opened with
  | Error _ as error -> error
  | Ok None -> Ok None
  | Ok (Some file) -> (
      let stat = Eio.File.stat file in
      let size = Optint.Int63.to_int64 stat.size in
      if stat.kind <> `Regular_file then
        err_read "%s is not a regular file" t.path
      else if
        size < 0L
        || size >= Int64.of_int max_int
        || size > Int64.of_int max_bytes
      then err_read "%s is too large to read" t.path
      else
        match
          Eio_fs.Nofollow.run ~max_bytes:(Int64.to_int size)
            ~validate:(fun _ -> Ok ())
            ~stat
            ~read:(fun buffer ->
              match Eio.Flow.single_read file buffer with
              | got -> got
              | exception End_of_file -> 0)
        with
        | Ok bytes ->
            Ok (Some { content = Cstruct.to_string bytes; perm = stat.perm })
        | Error `Too_large -> err_read "%s changed size while read" t.path
        | Error (`Invalid reason) -> err_read "%s: %s" t.path reason)
