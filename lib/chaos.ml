(* An adversarial [Eio.Fs.dir] wrapper for fault-injection testing. It composes
   with any base directory capability (the in-memory backend or a real one) and
   perturbs reads, writes, syncs, opens, stats and directory reads according to a
   schedule that is
   either seeded (for fuzzing) or scripted (for pinning an exact scenario). *)

open! Hermetic
open Eio.Std
open Chaos_core

type code = Chaos_core.code

module Fault = struct
  type kind =
    [ `Short_read
    | `Read_error
    | `Short_write
    | `Torn_write
    | `Write_error
    | `Sync_error
    | `Open_error
    | `Stat_error
    | `Swap ]

  type t =
    | Short_read of int
        (** Deliver at most [n] bytes of the requested read ([n >= 1]). *)
    | Read_error of code  (** Deliver nothing, raise a read error. *)
    | Short_write of int
        (** Accept at most [n] bytes of the offered write ([n >= 1]). *)
    | Torn_write of int
        (** Commit [n] bytes to the base, then raise: the durability hazard. *)
    | Write_error of code  (** Commit nothing, raise a write error. *)
    | Sync_error of code  (** Fail a flush/sync. *)
    | Open_error of code  (** Fail an open/open_dir. *)
    | Stat_error of code  (** Fail a stat. *)
    | Swap_symlink of string
        (** Perform the operation, then replace its path with a symlink to the
            given target: the check-to-use window a TOCTOU exploits. Scripted on
            a [`Stat] op, it lets the stat see the original file and the
            following open see a symlink, so a builder that reads the same
            pathname twice reads what was swapped in. Only meaningful in a
            scripted schedule. *)
    | Stat_unlinked
        (** Answer a stat with no link: the lookup's file lost its name to a
            rename before the stat read its attributes. Scripted only. *)

  let equal a b =
    match (a, b) with
    | Short_read x, Short_read y
    | Short_write x, Short_write y
    | Torn_write x, Torn_write y ->
        x = y
    | Read_error x, Read_error y
    | Write_error x, Write_error y
    | Sync_error x, Sync_error y
    | Open_error x, Open_error y
    | Stat_error x, Stat_error y ->
        x = y
    | Swap_symlink x, Swap_symlink y -> String.equal x y
    | Stat_unlinked, Stat_unlinked -> true
    | _ -> false

  let pp ppf = function
    | Short_read n -> Fmt.pf ppf "short-read(%d)" n
    | Read_error c -> Fmt.pf ppf "read-error(%s)" (code_name c)
    | Short_write n -> Fmt.pf ppf "short-write(%d)" n
    | Torn_write n -> Fmt.pf ppf "torn-write(%d)" n
    | Write_error c -> Fmt.pf ppf "write-error(%s)" (code_name c)
    | Sync_error c -> Fmt.pf ppf "sync-error(%s)" (code_name c)
    | Open_error c -> Fmt.pf ppf "open-error(%s)" (code_name c)
    | Stat_error c -> Fmt.pf ppf "stat-error(%s)" (code_name c)
    | Swap_symlink t -> Fmt.pf ppf "swap-symlink(%s)" t
    | Stat_unlinked -> Fmt.string ppf "stat-unlinked"
end

module Op = struct
  type kind = [ `Read | `Read_dir | `Write | `Sync | `Open | `Stat ]

  let equal_kind (a : kind) (b : kind) = a = b

  type t = {
    kind : kind;
    path : string;
    file_offset : int;  (** byte offset for reads/writes, [0] otherwise *)
    length : int;  (** bytes requested/offered, [0] otherwise *)
  }

  let pp_kind ppf = function
    | `Read -> Fmt.string ppf "read"
    | `Read_dir -> Fmt.string ppf "read-dir"
    | `Write -> Fmt.string ppf "write"
    | `Sync -> Fmt.string ppf "sync"
    | `Open -> Fmt.string ppf "open"
    | `Stat -> Fmt.string ppf "stat"

  let pp ppf t =
    Fmt.pf ppf "%a %s @%d+%d" pp_kind t.kind t.path t.file_offset t.length

  let read path ~offset ~len =
    { kind = `Read; path; file_offset = offset; length = len }

  let write path ~offset ~len =
    { kind = `Write; path; file_offset = offset; length = len }

  let read_dir path = { kind = `Read_dir; path; file_offset = 0; length = 0 }
  let sync path = { kind = `Sync; path; file_offset = 0; length = 0 }
  let open_ path = { kind = `Open; path; file_offset = 0; length = 0 }
  let stat path = { kind = `Stat; path; file_offset = 0; length = 0 }
end

module Schedule = struct
  type trigger =
    | Nth_op of int
        (** Fire on the [n]th operation the schedule is consulted for. *)
    | Op_on_path of { kind : Op.kind; path : string }
        (** Fire on the first [kind] operation on [path]. *)
    | Nth_op_on_path of { n : int; kind : Op.kind; path : string }
        (** Fire on the [n]th [kind] operation on [path]. *)
    | Write_covering of { path : string; file_offset : int }
        (** Fire on the first write on [path] whose byte range covers
            [file_offset]. *)

  type rule = { trigger : trigger; fault : Fault.t }
  type config = { probability : float; kinds : Fault.kind list }

  type t =
    | Empty
    | Scripted of {
        mutable rules : rule list;
        mutable n : int;
        seen : (Op.kind * string, int) Hashtbl.t;
            (* How many operations of each kind each path has had. *)
      }
    | Seeded of {
        seed : int;
        config : config;
        rng : Random.State.t;
        mutable n : int;
      }
    | Observed of { f : Op.t -> unit; inner : t }

  let empty = Empty
  let scripted rules = Scripted { rules; n = 0; seen = Hashtbl.create 8 }
  let observing f t = Observed { f; inner = t }

  let all_kinds =
    [
      `Short_read;
      `Read_error;
      `Short_write;
      `Torn_write;
      `Write_error;
      `Sync_error;
      `Open_error;
      `Stat_error;
    ]

  let seeded ?(probability = 0.5) ?(kinds = all_kinds) ~seed () =
    Seeded
      {
        seed;
        config = { probability; kinds };
        rng = Random.State.make [| seed |];
        n = 0;
      }

  let trigger_matches ~n ~on_path (op : Op.t) = function
    | Nth_op k -> k = n
    | Op_on_path { kind; path } ->
        Op.equal_kind op.kind kind && String.equal op.path path
    | Nth_op_on_path { n = k; kind; path } ->
        Op.equal_kind op.kind kind && String.equal op.path path && k = on_path
    | Write_covering { path; file_offset } ->
        Op.equal_kind op.kind `Write
        && String.equal op.path path
        && op.file_offset <= file_offset
        && file_offset < op.file_offset + op.length

  let applies_to (kind : Op.kind) (fk : Fault.kind) =
    match (kind, fk) with
    | `Read, (`Short_read | `Read_error) -> true
    | `Read_dir, `Read_error -> true
    | `Write, (`Short_write | `Torn_write | `Write_error) -> true
    | `Sync, `Sync_error -> true
    | `Open, `Open_error -> true
    | `Stat, `Stat_error -> true
    | _ -> false

  (* A count in [1, len-1] so the operation is split rather than passed through
     whole (or [1] when the operation is too small to split). *)
  let split_count rng len =
    if len <= 1 then 1 else 1 + Random.State.int rng (len - 1)

  let some_code rng = if Random.State.bool rng then `Enoent else `Eacces

  let build_fault rng (op : Op.t) : Fault.kind -> Fault.t = function
    | `Short_read -> Short_read (split_count rng op.length)
    | `Read_error -> Read_error `Eio
    | `Short_write -> Short_write (split_count rng op.length)
    | `Torn_write -> Torn_write (split_count rng op.length)
    | `Write_error -> Write_error `Enospc
    | `Sync_error -> Sync_error `Eio
    | `Open_error -> Open_error (some_code rng)
    | `Stat_error -> Stat_error (some_code rng)
    | `Swap ->
        (* A swap needs a concrete symlink target, so it has no random form; it is
           driven by a scripted rule, never a seed. [all_kinds] omits it, and
           [applies_to] excludes it, so a seeded schedule never reaches here. *)
        invalid_arg "Chaos: `Swap is scripted-only, not a seeded fault"

  let rec next t (op : Op.t) =
    match t with
    | Empty -> None
    | Observed { f; inner } ->
        f op;
        next inner op
    | Scripted s ->
        s.n <- s.n + 1;
        let key = (op.kind, op.path) in
        let on_path =
          1 + Option.value ~default:0 (Hashtbl.find_opt s.seen key)
        in
        Hashtbl.replace s.seen key on_path;
        let rec pick acc = function
          | [] -> None
          | r :: rest when trigger_matches ~n:s.n ~on_path op r.trigger ->
              s.rules <- List.rev_append acc rest;
              Some r.fault
          | r :: rest -> pick (r :: acc) rest
        in
        pick [] s.rules
    | Seeded s -> (
        s.n <- s.n + 1;
        let roll = Random.State.float s.rng 1.0 in
        if roll >= s.config.probability then None
        else
          let applicable = List.filter (applies_to op.kind) s.config.kinds in
          match applicable with
          | [] -> None
          | ks ->
              let k = List.nth ks (Random.State.int s.rng (List.length ks)) in
              Some (build_fault s.rng op k))

  let rec pp ppf = function
    | Empty -> Fmt.string ppf "empty"
    | Scripted s -> Fmt.pf ppf "scripted(%d rules)" (List.length s.rules)
    | Seeded s -> Fmt.pf ppf "seeded(seed=%d p=%g)" s.seed s.config.probability
    | Observed { inner; _ } -> Fmt.pf ppf "observed(%a)" pp inner
end

(* Take at most [n] bytes from the front of [bufs], sharing the underlying
   storage so a read still lands in the caller's buffers. *)
let take_v n bufs =
  let rec go acc remaining = function
    | _ when remaining <= 0 -> List.rev acc
    | [] -> List.rev acc
    | b :: bs ->
        let len = Cstruct.length b in
        if len <= remaining then go (b :: acc) (remaining - len) bs
        else List.rev (Cstruct.sub b 0 remaining :: acc)
  in
  if n <= 0 then [] else go [] n bufs

let clamp lo hi n = max lo (min hi n)

(* {2 File wrappers} *)

(* Reads are shared between the read-only and read-write wrappers; a read-write
   file coerces to read-only for these. [pos] is the shared streaming cursor. *)
let do_single_read sched path ~pos (base : Eio.File.ro_ty r) buf =
  let len = Cstruct.length buf in
  let op = Op.read path ~offset:!pos ~len in
  let buf =
    match Schedule.next sched op with
    | Some (Fault.Read_error c) -> raise_io c path
    | Some (Fault.Short_read n) -> Cstruct.sub buf 0 (clamp 1 len n)
    | _ -> buf
  in
  let got = Eio.Flow.single_read base buf in
  pos := !pos + got;
  got

let do_pread sched path (base : Eio.File.ro_ty r) ~file_offset bufs =
  let len = Cstruct.lenv bufs in
  let op = Op.read path ~offset:(Optint.Int63.to_int file_offset) ~len in
  let bufs =
    match Schedule.next sched op with
    | Some (Fault.Read_error c) -> raise_io c path
    | Some (Fault.Short_read n) -> take_v (clamp 1 len n) bufs
    | _ -> bufs
  in
  Eio.File.pread base ~file_offset bufs

let do_single_write sched path ~pos (base : Eio.File.rw_ty r) bufs =
  let len = Cstruct.lenv bufs in
  let op = Op.write path ~offset:!pos ~len in
  match Schedule.next sched op with
  | Some (Fault.Short_write n) ->
      let got = Eio.Flow.single_write base (take_v (clamp 1 len n) bufs) in
      pos := !pos + got;
      got
  | Some (Fault.Torn_write n) ->
      let n = clamp 0 len n in
      if n > 0 then Eio.Flow.write base (take_v n bufs);
      pos := !pos + n;
      Fmt.kstr (raise_io `Enospc) "%s torn@%d" path !pos
  | Some (Fault.Write_error c) -> raise_io c path
  | _ ->
      let got = Eio.Flow.single_write base bufs in
      pos := !pos + got;
      got

let do_pwrite sched path (base : Eio.File.rw_ty r) ~file_offset bufs =
  let len = Cstruct.lenv bufs in
  let off = Optint.Int63.to_int file_offset in
  let op = Op.write path ~offset:off ~len in
  match Schedule.next sched op with
  | Some (Fault.Short_write n) ->
      Eio.File.pwrite_single base ~file_offset (take_v (clamp 1 len n) bufs)
  | Some (Fault.Torn_write n) ->
      let n = clamp 0 len n in
      if n > 0 then Eio.File.pwrite_all base ~file_offset (take_v n bufs);
      Fmt.kstr (raise_io `Enospc) "%s torn@%d" path (off + n)
  | Some (Fault.Write_error c) -> raise_io c path
  | _ -> Eio.File.pwrite_single base ~file_offset bufs

let do_sync sched path (base : Eio.File.rw_ty r) =
  match Schedule.next sched (Op.sync path) with
  | Some (Fault.Sync_error c) -> raise_io c path
  | _ -> Eio.File.sync base

let do_stat sched path (base : Eio.File.ro_ty r) =
  match Schedule.next sched (Op.stat path) with
  | Some (Fault.Stat_error c) -> raise_io c path
  | Some Fault.Stat_unlinked -> { (Eio.File.stat base) with nlink = 0L }
  | _ -> Eio.File.stat base

(* One record backs both wrappers. [ro] is always present (reads work on either
   kind); [rw] is present exactly when the file was opened read-write, and is
   the same underlying resource as [ro]. *)
type file = {
  sched : Schedule.t;
  path : string;
  pos : int ref;
  ro : Eio.File.ro_ty r;
  rw : Eio.File.rw_ty r option;
}

(* Read-write is invariant: the read-write handler is only ever attached to a
   file constructed with [rw = Some _]. *)
let writable t = match t.rw with Some rw -> rw | None -> assert false

module Ro_impl = struct
  type t = file

  let read_methods = []
  let single_read t buf = do_single_read t.sched t.path ~pos:t.pos t.ro buf
  let pread t ~file_offset bufs = do_pread t.sched t.path t.ro ~file_offset bufs
  let stat t = do_stat t.sched t.path t.ro
  let seek t off cmd = Eio.File.seek t.ro off cmd
  let close t = close_resource t.ro
end

let ro_handler = Eio.File.Pi.ro (module Ro_impl)

let wrap_ro sched ~path base : Eio.File.ro_ty r =
  Eio.Resource.T ({ sched; path; pos = ref 0; ro = base; rw = None }, ro_handler)

module Rw_impl = struct
  type t = file

  let read_methods = []
  let single_read t buf = do_single_read t.sched t.path ~pos:t.pos t.ro buf
  let pread t ~file_offset bufs = do_pread t.sched t.path t.ro ~file_offset bufs
  let stat t = do_stat t.sched t.path t.ro
  let seek t off cmd = Eio.File.seek t.ro off cmd
  let close t = close_resource t.ro

  let single_write t bufs =
    do_single_write t.sched t.path ~pos:t.pos (writable t) bufs

  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src

  let pwrite t ~file_offset bufs =
    do_pwrite t.sched t.path (writable t) ~file_offset bufs

  let sync t = do_sync t.sched t.path (writable t)
  let truncate t len = Eio.File.truncate (writable t) len
end

let wrap_rw sched ~path base : Eio.File.rw_ty r =
  let state =
    {
      sched;
      path;
      pos = ref 0;
      ro = (base :> Eio.File.ro_ty r);
      rw = Some base;
    }
  in
  let (Eio.Resource.T (bv, bops)) = base in
  rw_over (module Rw_impl) state bv bops

(* {2 Directory wrapper} *)

(* [owns] is whether closing the wrapper closes [base]: a subdirectory opened
   through the wrapper is the wrapper's, the base given to {!wrap} stays its
   caller's. *)
type dir = {
  base : Eio.Fs.dir_ty r;
  boxed : base_dir;
  sched : Schedule.t;
  owns : bool;
}

(* Expose the wrapped base so a rename target that is itself a chaos directory
   can be unwrapped before it reaches the base backend. *)
type (_, _, _) Eio.Resource.pi +=
  | Chaos_base : ('t, 't -> Eio.Fs.dir_ty r, [> `Chaos ]) Eio.Resource.pi

let base_dir (Eio.Resource.T (t, ops)) =
  match Eio.Resource.get_opt ops Chaos_base with
  | None -> None
  | Some get -> Some (get t)

let wrap_dir_hook :
    (base:Eio.Fs.dir_ty r -> sched:Schedule.t -> [ `Close | Eio.Fs.dir_ty ] r)
    ref =
  ref (fun ~base:_ ~sched:_ -> assert false)

(* A swap fires AFTER the scheduled operation: the name is unlinked and made a
   symlink to the target, so everything resolving the path afterwards reaches
   the target -- the check-to-use window a TOCTOU exploits. *)
let swap_after boxed fault path =
  match fault with
  | Some (Fault.Swap_symlink target) ->
      let (Base_dir ((module B), bv)) = boxed in
      remove_at boxed path;
      B.symlink ~link_to:target bv path
  | Some _ | None -> ()

module Dir_impl = struct
  let open_in t ~sw ~follow path =
    let fault = Schedule.next t.sched (Op.open_ path) in
    (match fault with
    | Some (Fault.Open_error c) -> raise_open c path
    | _ -> ());
    let (Base_dir ((module B), bv)) = t.boxed in
    let file = B.open_in bv ~sw ~follow path in
    swap_after t.boxed fault path;
    wrap_ro t.sched ~path file

  let open_out t ~sw ~follow ~append ~create path =
    let fault = Schedule.next t.sched (Op.open_ path) in
    (match fault with
    | Some (Fault.Open_error c) -> raise_open c path
    | _ -> ());
    let (Base_dir ((module B), bv)) = t.boxed in
    let file = B.open_out bv ~sw ~follow ~append ~create path in
    swap_after t.boxed fault path;
    wrap_rw t.sched ~path file

  let open_subtree t ~sw path =
    let fault = Schedule.next t.sched (Op.open_ path) in
    (match fault with
    | Some (Fault.Open_error c) -> raise_open c path
    | _ -> ());
    let (Base_dir ((module B), bv)) = t.boxed in
    let sub = B.open_subtree bv ~sw path in
    swap_after t.boxed fault path;
    !wrap_dir_hook ~base:(sub :> Eio.Fs.dir_ty r) ~sched:t.sched

  let stat t ~follow path =
    let fault = Schedule.next t.sched (Op.stat path) in
    (match fault with
    | Some (Fault.Stat_error c) -> raise_open c path
    | _ -> ());
    let (Base_dir ((module B), bv)) = t.boxed in
    let result = B.stat bv ~follow path in
    swap_after t.boxed fault path;
    match fault with
    | Some Fault.Stat_unlinked -> { result with nlink = 0L }
    | _ -> result

  let mkdir t ~perm path =
    let (Base_dir ((module B), bv)) = t.boxed in
    B.mkdir bv ~perm path

  let read_dir t path =
    (match Schedule.next t.sched (Op.read_dir path) with
    | Some (Fault.Read_error c) -> raise_io c path
    | _ -> ());
    let (Base_dir ((module B), bv)) = t.boxed in
    B.read_dir bv path

  let with_dir_entries t path fn =
    (match Schedule.next t.sched (Op.read_dir path) with
    | Some (Fault.Read_error c) -> raise_io c path
    | _ -> ());
    let (Base_dir ((module B), bv)) = t.boxed in
    B.with_dir_entries bv path fn

  let unlink t path =
    let (Base_dir ((module B), bv)) = t.boxed in
    B.unlink bv path

  let rmdir t path =
    let (Base_dir ((module B), bv)) = t.boxed in
    B.rmdir bv path

  let rename t old_path new_dir new_path =
    let (Eio.Resource.T (nv, nops)) = new_dir in
    let target =
      match Eio.Resource.get_opt nops Chaos_base with
      | Some unwrap -> unwrap nv
      | None -> (new_dir :> Eio.Fs.dir_ty r)
    in
    let (Base_dir ((module B), bv)) = t.boxed in
    B.rename bv old_path target new_path

  let rename_exclusive t backend ~source ~target:(new_dir, new_path) =
    let target =
      match base_dir new_dir with Some base -> base | None -> new_dir
    in
    Eio_fs_sync.Rename.exclusive backend (t.base, source) (target, new_path)

  let read_link t path =
    let (Base_dir ((module B), bv)) = t.boxed in
    B.read_link bv path

  let symlink ~link_to t path =
    let (Base_dir ((module B), bv)) = t.boxed in
    B.symlink ~link_to bv path

  let chmod t ~follow ~perm path =
    let (Base_dir ((module B), bv)) = t.boxed in
    B.chmod bv ~follow ~perm path

  let chown ~follow ?uid ?gid t path =
    let (Base_dir ((module B), bv)) = t.boxed in
    B.chown ~follow ?uid ?gid bv path

  let native t path =
    let (Base_dir ((module B), bv)) = t.boxed in
    B.native bv path

  let pp ppf t =
    let (Base_dir ((module B), bv)) = t.boxed in
    Fmt.pf ppf "chaos(%a)" B.pp bv

  (* Path syntax is a property of the backend, not of an instance, so the
     wrapper cannot take it from the base it boxes: it states the POSIX
     syntax every base here uses. *)
  include Eio_utils.Posix_path
end

(* A file of the base the caller opened already, at [path]: the schedule
   answers for it as for an open of [path] through the wrapper. *)
let adopt_open t ~path file =
  let fault = Schedule.next t.sched (Op.open_ path) in
  (match fault with Some (Fault.Open_error c) -> raise_open c path | _ -> ());
  let file = Eio_fs_sync.adopt (t.base, path) file in
  swap_after t.boxed fault path;
  wrap_rw t.sched ~path file

let dir_extra_bindings state =
  [
    Eio.Resource.H
      (Eio.Resource.Close, fun _ -> if state.owns then close_resource state.base);
    Eio.Resource.H (Chaos_base, fun _ -> state.base);
    Eio.Resource.H
      ( Eio_fs_sync.Rename.Exclusive,
        fun _ backend ~source ~target ->
          Dir_impl.rename_exclusive state backend ~source ~target );
    Eio.Resource.H
      ( Eio_fs_sync.Process_local,
        fun _ -> Eio_fs_sync.is_process_local state.base );
    Eio.Resource.H
      (Eio_fs_sync.Modeless, fun _ -> Eio_fs_sync.is_modeless state.base);
    Eio.Resource.H
      (Eio_fs_sync.Adopt, fun _ ~path file -> adopt_open state ~path file);
    Eio.Resource.H
      ( Eio_fs_sync.Dir_sync,
        fun _ ~path ->
          (match Schedule.next state.sched (Op.sync path) with
          | Some (Fault.Sync_error c) -> raise_io c path
          | _ -> ());
          Eio_fs_sync.sync_dir (state.base, path) );
  ]

(* Keep the base value and every backend binding. A directory's native
   process-cwd capability is not part of the portable DIR interface; boxing
   the value and replacing its handler discards that capability. The closure
   supplies the schedule only to the operations Chaos owns. *)
let wrap_dir ~owns ~base ~sched : [ `Close | Eio.Fs.dir_ty ] r =
  let (Eio.Resource.T (bv, bops)) = base in
  let module B = (val Eio.Resource.get bops Eio.Fs.Pi.Dir) in
  let state = { base; boxed = Base_dir ((module B), bv); sched; owns } in
  let module O = struct
    include B

    let open_in _ ~sw ~follow path = Dir_impl.open_in state ~sw ~follow path

    let open_out _ ~sw ~follow ~append ~create path =
      Dir_impl.open_out state ~sw ~follow ~append ~create path

    let open_subtree _ ~sw path = Dir_impl.open_subtree state ~sw path
    let stat _ ~follow path = Dir_impl.stat state ~follow path
    let mkdir _ ~perm path = Dir_impl.mkdir state ~perm path
    let read_dir _ path = Dir_impl.read_dir state path
    let with_dir_entries _ path fn = Dir_impl.with_dir_entries state path fn
    let unlink _ path = Dir_impl.unlink state path
    let rmdir _ path = Dir_impl.rmdir state path

    let rename _ old_path new_dir new_path =
      Dir_impl.rename state old_path new_dir new_path

    let read_link _ path = Dir_impl.read_link state path
    let symlink ~link_to _ path = Dir_impl.symlink ~link_to state path
    let chmod _ ~follow ~perm path = Dir_impl.chmod state ~follow ~perm path

    let chown ~follow ?uid ?gid _ path =
      Dir_impl.chown ~follow ?uid ?gid state path

    let native _ path = Dir_impl.native state path
    let pp ppf _ = Dir_impl.pp ppf state
  end in
  let ops =
    Eio.Resource.handler
      ((Eio.Resource.H (Eio.Fs.Pi.Dir, (module O)) :: dir_extra_bindings state)
      @ Eio.Resource.bindings bops)
  in
  (Eio.Resource.T (bv, ops) :> [ `Close | Eio.Fs.dir_ty ] r)

let () = wrap_dir_hook := wrap_dir ~owns:true

let wrap sched (base, path) =
  (wrap_dir ~owns:false ~base:(base :> Eio.Fs.dir_ty r) ~sched, path)

(* {2 Crash / durability model} *)

module Crash = Chaos_crash
