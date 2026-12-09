open At

let float_of_time seconds nanoseconds =
  let seconds = Int64.to_float seconds in
  let value = seconds +. (float nanoseconds /. 1e9) in
  if floor value = seconds then value else Float.pred value

(* {2 Calls on the calling thread} *)

external fstatat : string -> bool -> bytes -> unit
  = "caml_eio_fs_inline_fstatat"

external openat : string -> int -> int -> Unix.file_descr
  = "caml_eio_fs_inline_openat"

external readdir : Unix.dir_handle -> Eio.File.Stat.kind * string
  = "caml_eio_fs_inline_readdir"

external fstat : Unix.file_descr -> bytes -> unit = "caml_eio_fs_inline_fstat"

(* A read or a write between the descriptor and a bigarray, at the
   descriptor's offset when the offset given is negative. *)
external read_ba : Unix.file_descr -> int -> Cstruct.buffer -> int -> int -> int
  = "caml_eio_fs_inline_read"

external write_ba :
  Unix.file_descr -> int -> Cstruct.buffer -> int -> int -> int
  = "caml_eio_fs_inline_write"

let kind = function
  | 1 -> `Fifo
  | 2 -> `Character_special
  | 3 -> `Directory
  | 4 -> `Block_device
  | 5 -> `Regular_file
  | 6 -> `Symbolic_link
  | 7 -> `Socket
  | _ -> `Unknown

(* The stat caml_eio_fs_inline_fstatat and caml_eio_fs_inline_fstat write,
   field by field as a backend's own stat of the same file reads. *)
let stat_of stat =
  let buf = Bytes.create (17 * 8) in
  eio_unix_errors (fun () -> stat buf);
  let field i = Bytes.get_int64_ne buf (i * 8) in
  let int i = Int64.to_int (field i) in
  Eio.File.Stat.
    {
      dev = field 0;
      ino = field 1;
      kind = kind (int 2);
      perm = int 3;
      nlink = field 4;
      uid = field 5;
      gid = field 6;
      rdev = field 7;
      size = Optint.Int63.of_int64 (field 8);
      blksize = field 9;
      blocks = field 10;
      atime = float_of_time (field 11) (int 12);
      mtime = float_of_time (field 13) (int 14);
      ctime = float_of_time (field 15) (int 16);
    }

let stat_path ~follow path = stat_of (fstatat path follow)

(* A file opened to read, whose reads, positioned reads, status, seeks and
   close are calls on the calling thread: a backend's own file hands its reads
   to a system thread or to io_uring, which on procfs punts each to a kernel
   worker, and yields at each. As a backend builds each descriptor from one
   read-write implementation, a write is answered as write(2) answers one on a
   descriptor opened to read, and a sync, which waits on the device, is made on
   a system thread. *)
module File = struct
  type t = Eio_unix.Fd.t

  let use t name f = eio_unix_errors (fun () -> Eio_unix.Fd.use_exn name t f)

  (* A call moves at most 65536 bytes, as caml_eio_fs_pread does, from the
     first buffer that is not empty, as a backend's readv returns. *)
  let chunk bufs =
    Option.map
      (fun (b : Cstruct.t) -> (b, min b.len 65536))
      (List.find_opt (fun (b : Cstruct.t) -> b.len > 0) bufs)

  let io t name call ~off bufs =
    match chunk bufs with
    | None -> 0
    | Some (buf, len) ->
        use t name (fun fd -> call fd off buf.Cstruct.buffer buf.off len)

  let at file_offset =
    let off = Optint.Int63.to_int file_offset in
    if off < 0 then invalid_arg "Eio_fs_unix.Inline.fs: a negative offset";
    off

  let read t name ~off bufs =
    match io t name read_ba ~off bufs with 0 -> raise End_of_file | n -> n

  let single_read t buf = read t "read" ~off:(-1) [ buf ]
  let read_methods = []
  let pread t ~file_offset bufs = read t "pread" ~off:(at file_offset) bufs
  let single_write t bufs = io t "write" write_ba ~off:(-1) bufs

  let pwrite t ~file_offset bufs =
    io t "pwrite" write_ba ~off:(at file_offset) bufs

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src
  let stat t = use t "fstat" (fun fd -> stat_of (fstat fd))

  let seek t off whence =
    let whence =
      match whence with
      | `Set -> Unix.SEEK_SET
      | `Cur -> Unix.SEEK_CUR
      | `End -> Unix.SEEK_END
    in
    use t "lseek" (fun fd ->
        Optint.Int63.of_int64
          (Unix.LargeFile.lseek fd (Optint.Int63.to_int64 off) whence))

  let off_thread t name f =
    use t name (fun fd ->
        Eio_unix.run_in_systhread ~label:name (fun () -> f fd))

  let sync t = off_thread t "fsync" Unix.fsync

  let truncate t len =
    off_thread t "ftruncate" (fun fd ->
        Unix.LargeFile.ftruncate fd (Optint.Int63.to_int64 len))

  let close = Eio_unix.Fd.close
end

let file_handler =
  Eio.Resource.handler
    (Eio.Resource.H (Eio_unix.Resource.T, Fun.id)
    :: Eio.Resource.bindings (Eio.File.Pi.rw (module File)))

(* The bits caml_eio_fs_inline_openat reads. *)
let flags ~write ~append ~follow (create : Eio.Fs.create) =
  let bit b n = if b then n else 0 in
  let create =
    match create with
    | `Never -> 0
    | `If_missing _ -> 4
    | `Or_truncate _ -> 4 lor 8
    | `Exclusive _ -> 4 lor 16
  in
  bit write 1 lor bit append 2 lor create lor bit (not follow) 32

let perm : Eio.Fs.create -> int = function
  | `Never -> 0
  | `If_missing p | `Or_truncate p | `Exclusive p -> p

let open_fd ~write ~append ~follow ~create path =
  eio_unix_errors (fun () ->
      openat path (flags ~write ~append ~follow create) (perm create))

module Make (B : Eio.Fs.Pi.DIR) = struct
  include B

  let resolve t path =
    match B.native t path with
    | Some p -> p
    | None -> invalid_arg "Eio_fs_unix.Inline.fs: a path with no native form"

  let stat t ~follow path = stat_path ~follow (resolve t path)

  let open_in t ~sw ~follow path =
    let fd =
      open_fd ~write:false ~append:false ~follow ~create:`Never (resolve t path)
    in
    match Unix.fstat fd with
    | { st_kind = S_FIFO; _ } ->
        (* A FIFO is read as the root reads one, awaiting its writer. *)
        Unix.close fd;
        B.open_in t ~sw ~follow path
    | _ ->
        let fd = Eio_unix.Fd.of_unix ~sw ~blocking:true ~close_unix:true fd in
        (Eio.Resource.T (fd, file_handler) :> Eio.File.ro_ty Eio.Resource.t)
    | exception e ->
        Unix.close fd;
        raise e

  let open_out t ~sw ~follow ~append ~create path =
    let fd = open_fd ~write:true ~append ~follow ~create (resolve t path) in
    (Eio_unix.File.import_rw ~sw ~close_unix:true fd
      :> Eio.File.rw_ty Eio.Resource.t)

  let read_link t path =
    if String.ends_with ~suffix:"/" path then B.read_link t path
    else eio_unix_errors (fun () -> Unix.readlink (resolve t path))

  (* The names but [.] and [..], as Eio_posix lists them before
     Eio.Path.read_dir sorts them. *)
  let read_dir t path =
    let path = match resolve t path with "" -> "." | p -> p in
    eio_unix_errors @@ fun () ->
    let h = Unix.opendir path in
    let rec names acc =
      match Unix.readdir h with
      | "." | ".." -> names acc
      | name -> names (name :: acc)
      | exception End_of_file -> acc
    in
    Fun.protect ~finally:(fun () -> Unix.closedir h) (fun () -> names [])

  (* [fn] of the entries but [.] and [..], each with the kind the
     directory records for it, read as [fn] takes them. *)
  let with_dir_entries t path fn =
    let path = match resolve t path with "" -> "." | p -> p in
    let h = eio_unix_errors (fun () -> Unix.opendir path) in
    let rec next () =
      match eio_unix_errors (fun () -> readdir h) with
      | _, ("." | "..") -> next ()
      | entry -> Some entry
      | exception End_of_file -> None
    in
    Fun.protect
      ~finally:(fun () -> Unix.closedir h)
      (fun () -> fn (Seq.of_dispenser next))
end

let fs (env : < fs : Eio.Fs.dir_ty Eio.Path.t ; .. >) =
  let Eio.Resource.T (bv, bops), root = env#fs in
  let module B = (val Eio.Resource.get bops Eio.Fs.Pi.Dir) in
  let module O = Make (B) in
  let ops =
    Eio.Resource.handler
      (Eio.Resource.H (Eio.Fs.Pi.Dir, (module O)) :: Eio.Resource.bindings bops)
  in
  ((Eio.Resource.T (bv, ops) :> Eio.Fs.dir_ty Eio.Resource.t), root)
