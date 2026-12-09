(* eio_fs_unix.mli, errors: the system's reason for a failed file operation,
   in the words of strerror(3), whatever shape Eio or Unix raised it in. *)

open Holder

(* A backend error that is no system call, as the in-memory backend's. *)
type Eio.Exn.Backend.t += Mem

let io err = Eio.Exn.create err
let unix code call arg = Eio_unix.Unix_error (code, call, arg)

let triple =
  Alcotest.(
    option
      (triple
         (testable
            (fun ppf c -> Fmt.string ppf (Unix.error_message c))
            Stdlib.( = ))
         string string))

let reason what want e =
  Alcotest.(check string) what want (Eio_fs_unix.error_message e)

(* eio_linux reports a write past RLIMIT_FSIZE as
   [Eio.Io (Eio.Exn.X (Unix_error (EFBIG, "writev", "")))]. Catches the
   exception's own text, ["Eio.Io Unix_error (File too large, ...)"], given as
   the reason. *)
let test_backend_error () =
  let e = io (Eio.Exn.X (unix EFBIG "writev" "")) in
  Alcotest.check triple "the call"
    (Some (EFBIG, "writev", ""))
    (Eio_fs_unix.unix_error e);
  reason "the reason" "File too large" e

(* A filesystem class carrying the call reads as the call's own code, not the
   class's: catches EACCES given for an EPERM refusal. *)
let test_class_with_call () =
  let e = io (Eio.Fs.E (Permission_denied (unix EPERM "unlinkat" "x"))) in
  Alcotest.check triple "the call"
    (Some (EPERM, "unlinkat", "x"))
    (Eio_fs_unix.unix_error e);
  reason "the reason" "Operation not permitted" e;
  let e = io (Eio.Fs.E (Already_exists (unix EEXIST "mkdirat" "d"))) in
  Alcotest.check triple "exists"
    (Some (EEXIST, "mkdirat", "d"))
    (Eio_fs_unix.unix_error e);
  let e = io (Eio.Fs.E (Not_found (unix ENOENT "openat" "f"))) in
  Alcotest.check triple "missing"
    (Some (ENOENT, "openat", "f"))
    (Eio_fs_unix.unix_error e)

(* A class with no call, as the in-memory backend raises it, reads as the
   code it stands for. *)
let test_class_without_call () =
  let none what e =
    Alcotest.check triple what None (Eio_fs_unix.unix_error e)
  in
  let e = io (Eio.Fs.E File_too_large) in
  none "too large" e;
  reason "too large" "File too large" e;
  reason "symlink" "Too many levels of symbolic links" (io (Eio.Fs.E Symlink));
  reason "not found" "No such file or directory" (io (Eio.Fs.E (Not_found Mem)))

let test_unix_error () =
  let e = Unix.Unix_error (ENOSPC, "write", "") in
  Alcotest.check triple "the call"
    (Some (ENOSPC, "write", ""))
    (Eio_fs_unix.unix_error e);
  reason "the reason" "No space left on device" e

let test_other_exception () =
  Alcotest.check triple "none" None (Eio_fs_unix.unix_error (Failure "x"));
  reason "printed" "Failure(\"x\")" (Failure "x")

(* What the running backend raises for a missing file: catches a shape this
   platform's backend raises that the match leaves out. *)
let test_real_backend () =
  with_real_dir_env @@ fun _env dir ->
  match Eio.Path.load Eio.Path.(dir / "missing") with
  | _ -> Alcotest.fail "a missing file loaded"
  | exception (Eio.Io _ as e) ->
      (match Eio_fs_unix.unix_error e with
      | Some (ENOENT, _, _) -> ()
      | _ -> Alcotest.failf "no ENOENT in %a" Eio.Exn.pp e);
      reason "the reason" "No such file or directory" e

let suite =
  ( "error",
    [
      Alcotest.test_case "backend error" `Quick test_backend_error;
      Alcotest.test_case "class with a call" `Quick test_class_with_call;
      Alcotest.test_case "class without a call" `Quick test_class_without_call;
      Alcotest.test_case "Unix error" `Quick test_unix_error;
      Alcotest.test_case "other exception" `Quick test_other_exception;
      Alcotest.test_case "real backend" `Quick test_real_backend;
    ] )
