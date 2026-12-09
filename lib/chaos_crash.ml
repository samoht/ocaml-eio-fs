(* A companion to the schedule-driven wrapper that models power-loss durability:
   a write is un-synced until a [sync] on its file, and a crash may drop or
   reorder un-synced writes. Writes and reads are delegated unchanged while the
   workload runs; the base is rewritten only at crash time. *)

open! Hermetic
open Eio.Std
open Chaos_core

type boxed = base_dir
(* Reuse the boxed base directory from the perturbing wrapper. *)

let raise_power_lost () = raise_io `Eio "power lost"

open Crash_image

(* The model observes the disk as a disk, not as a user: a file whose mode
   denies reading (a write-only spool) is still bytes on the platter. Grant
   owner read for the duration of the model's own reads and restore the
   exact mode after. *)
let with_readable (Base_dir ((module B), bv)) path fn =
  let restore =
    match B.stat bv ~follow:false path with
    | exception Eio.Io _ -> None
    | { kind = `Regular_file; perm; _ } when perm land 0o400 = 0 ->
        B.chmod bv ~follow:true ~perm:(perm lor 0o400) path;
        Some perm
    | _ -> None
  in
  Fun.protect
    ~finally:(fun () ->
      match restore with
      | Some perm -> (
          try B.chmod bv ~follow:true ~perm path
          with Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> ())
      | None -> ())
    fn

(* The base content before a truncating open, used to seed a file's durable
   baseline. A missing path, or one that is not a regular file, seeds an empty
   baseline. *)
let read_existing (Base_dir ((module B), bv) as owner) path =
  match B.stat bv ~follow:true path with
  | exception Eio.Io _ -> Cstruct.empty
  | { kind = `Regular_file; _ } -> (
      try
        with_readable owner path (fun () ->
            Switch.run (fun sw -> read_all (B.open_in bv ~sw ~follow:true path)))
      with Eio.Io _ -> Cstruct.empty)
  | _ -> Cstruct.empty

(* [durable] is the content as of the last [sync]; the pending changes live in
   the controller's log. [owner] and [rel] locate the file under the wrapped
   root so a crash can rewrite it after intermediate subtrees close; both move
   on rename. *)
type fstate = {
  mutable owner : boxed;
  mutable rel : string;
  mutable perm : int;
  mutable durable : Cstruct.t;
}

type entry = { efs : fstate; change : change; seq : int }

(* What kind of un-synced change a journal entry records, as seen by a
   scripted survival predicate. *)
type op_kind =
  | Data
  | Create
  | Mkdir
  | Unlink
  | Rmdir
  | Symlink of { target : string }
  | Rename of { dest : string }

let equal_op_kind (a : op_kind) b =
  match (a, b) with
  | Data, Data | Create, Create | Mkdir, Mkdir -> true
  | Unlink, Unlink | Rmdir, Rmdir -> true
  | Symlink a, Symlink b -> String.equal a.target b.target
  | Rename a, Rename b -> String.equal a.dest b.dest
  | (Data | Create | Mkdir | Unlink | Rmdir | Symlink _ | Rename _), _ -> false

type unsynced = {
  path : string;
  kind : op_kind;
  offset : int;
  length : int;
  seq : int;
}
(* An un-synced change, as seen by a scripted survival predicate. *)

(* Directory durability uses whole-tree snapshots: metadata operations are
   rare, and a snapshot makes rename rollback atomic and unambiguous. *)
type tree =
  | File of { data : Cstruct.t; perm : int }
  | Dir of { perm : int; entries : (string * tree) list }
  | Link of string

type location = fstate * boxed * string
type delta = (string list * tree option) list
(* The namespace effect of one directory operation: each path it touched and
   the node it holds afterwards, [None] for a name it freed. Replaying a
   set's deltas in program order reproduces those operations alone, which a
   whole-tree snapshot cannot do once the set is not a journal prefix. *)

type metadata_entry = {
  meta : unsynced;
  tree : tree;
  delta : delta;
  locations : location list;
}

(** How the post-crash image reconstructs from the un-synced writes. *)
type policy =
  | Drop_unsynced
      (** Every un-synced write is lost; only synced data survives. The strict
          "power cut, nothing pending reached the platter" model. *)
  | Reorder_unsynced of int
      (** Seeded: each un-synced write survives on an even coin and the
          survivors are applied in a seeded-shuffled order, so a later write may
          land while an earlier one is lost. The [int] is the seed; the same
          seed and workload reproduce the same image. *)
  | Survive of (unsynced -> bool)
      (** Scripted: an un-synced write survives iff the predicate holds;
          survivors keep program order. Pins an exact scenario -- for example
          keep the generation pointer but drop the data block it references. *)

(** When a crash fires while the workload runs. *)
type trigger =
  | Manual  (** Only an explicit {!crash} (or {!post_crash}) fires it. *)
  | After_write of { path : string; file_offset : int }
      (** Crash right after the write covering [file_offset] on [path] commits,
          before any following sync. *)
  | Nth_op of int
      (** Crash on the [n]th durability op (writes and syncs, 1-based). *)
  | After_dir_op of { kind : op_kind; path : string }
      (** Crash once that directory operation has entered the metadata journal,
          before any following operation can commit it. *)
  | After_nth_dir_op of { n : int; kind : op_kind; path : string }
      (** As [After_dir_op], on the [n]th such operation (1-based). *)

(* What a crash image holds of a change made other than through the
   wrapper. *)
type outside = Dropped | Kept

type base_dir = Eio.Fs.dir_ty Eio.Path.t
(** The backing store handed back after a crash. *)

type t = {
  policy : policy;
  trigger : trigger;
  outside : outside;
  mutable base : base_dir option;
  files : (string, fstate) Hashtbl.t;
  mutable log : entry list; (* newest first *)
  mutable metadata : metadata_entry list; (* newest first *)
  mutable durable_tree : tree option;
  mutable durable_locations : location list;
  mutable seq : int;
  mutable ops : int;
  mutable dir_matches : int;
      (* The directory operations [After_nth_dir_op] names, met so far. *)
  mutable crashed : bool;
  stopped : unit -> unit;
}

let clog_change ctl fs change =
  ctl.seq <- ctl.seq + 1;
  ctl.log <- { efs = fs; change; seq = ctl.seq } :: ctl.log

let clog_write ctl fs ~offset data = clog_change ctl fs (Write { offset; data })

let unsynced_of_entry e =
  match e.change with
  | Write { offset; data } ->
      {
        path = e.efs.rel;
        kind = Data;
        offset;
        length = Cstruct.length data;
        seq = e.seq;
      }
  | Truncate n ->
      { path = e.efs.rel; kind = Data; offset = n; length = 0; seq = e.seq }

let unsynced ctl =
  let data = List.map unsynced_of_entry ctl.log in
  let metadata = List.map (fun e -> e.meta) ctl.metadata in
  List.sort
    (fun (a : unsynced) (b : unsynced) -> Int.compare a.seq b.seq)
    (data @ metadata)

(* The bytes of the regular file [path], or [None] when it is no regular
   file. *)
let current_data (Base_dir ((module B), bv) as owner) path =
  match B.stat bv ~follow:false path with
  | { kind = `Regular_file; _ } ->
      Some
        (with_readable owner path (fun () ->
             Switch.run (fun sw ->
                 read_all (B.open_in bv ~sw ~follow:true path))))
  | _ | (exception Eio.Io _) -> None

(* Rewrite the base file to [content], unless it holds it already: truncate
   and re-lay the bytes. A file
   staged read-only or write-only cannot be reopened O_RDWR, so grant the
   owner read and write bits for the duration of the rewrite and restore
   the exact mode after. *)
let rewrite fs content =
  let (Base_dir ((module B), bv)) = fs.owner in
  let restore =
    match B.stat bv ~follow:true fs.rel with
    | exception Eio.Io _ -> None
    | { kind = `Regular_file; perm; _ } when perm land 0o600 <> 0o600 ->
        B.chmod bv ~follow:true ~perm:(perm lor 0o600) fs.rel;
        Some perm
    | _ -> None
  in
  Fun.protect ~finally:(fun () ->
      match restore with
      | Some perm -> B.chmod bv ~follow:true ~perm fs.rel
      | None -> ())
  @@ fun () ->
  match current_data fs.owner fs.rel with
  | Some now when Cstruct.equal now content -> ()
  | _ ->
      Switch.run @@ fun sw ->
      let f =
        B.open_out bv ~sw ~follow:true ~append:false
          ~create:(`Or_truncate fs.perm) fs.rel
      in
      if Cstruct.length content > 0 then
        Eio.File.pwrite_all f ~file_offset:Optint.Int63.zero [ content ]

let box_dir (Eio.Resource.T (v, ops)) =
  Base_dir (Eio.Resource.get ops Eio.Fs.Pi.Dir, v)

let is_gone = function
  | Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> true
  | _ -> false

(* The tree at [path] as the reads find it. The workload's other processes
   write the tree while it is read: an entry one of them removes between the
   listing and its own read is not in the snapshot, as it is not on the
   disk. *)
let rec snapshot_at (Base_dir ((module B), bv) as owner) path =
  match B.stat bv ~follow:false path with
  | { kind = `Regular_file; perm; _ } ->
      let data =
        with_readable owner path (fun () ->
            Switch.run (fun sw -> read_all (B.open_in bv ~sw ~follow:true path)))
        |> copy_cs
      in
      File { data; perm }
  | { kind = `Directory; perm; _ } ->
      let entries =
        B.read_dir bv path |> List.sort String.compare
        |> List.filter_map (fun name ->
            let child = Eio_fs_path.append path name in
            match snapshot_at owner child with
            | tree -> Some (name, tree)
            | exception e when is_gone e -> None)
      in
      Dir { perm; entries }
  | { kind = `Symbolic_link; _ } -> Link (B.read_link bv path)
  | _ -> invalid_arg "Chaos.Crash: unsupported filesystem entry"

(* The base at [path] made [tree], in place: an entry that already holds
   what [tree] says is left as it stands, its inode and times with it, as a
   file a power cut spared keeps them on a disk. *)
let rec restore_at (Base_dir ((module B), bv) as owner) path tree =
  let kind =
    match B.stat bv ~follow:false path with
    | st -> Some (st.kind, st.perm)
    | exception Eio.Io _ -> None
  in
  match (tree, kind) with
  | File { data; perm }, Some (`Regular_file, was) ->
      (match current_data owner path with
      | Some now when Cstruct.equal now data -> ()
      | _ ->
          Switch.run @@ fun sw ->
          let f =
            B.open_out bv ~sw ~follow:false ~append:false
              ~create:(`Or_truncate perm) path
          in
          if Cstruct.length data > 0 then
            Eio.File.pwrite_all f ~file_offset:Optint.Int63.zero [ data ]);
      if not (Int.equal was perm) then B.chmod bv ~follow:false ~perm path
  | File { data; perm }, _ ->
      remove_at owner path;
      Switch.run @@ fun sw ->
      let f =
        B.open_out bv ~sw ~follow:true ~append:false ~create:(`Or_truncate perm)
          path
      in
      if Cstruct.length data > 0 then
        Eio.File.pwrite_all f ~file_offset:Optint.Int63.zero [ data ];
      B.chmod bv ~follow:true ~perm path
  | Link target, Some (`Symbolic_link, _)
    when String.equal (B.read_link bv path) target ->
      ()
  | Link target, _ ->
      remove_at owner path;
      B.symlink ~link_to:target bv path
  | Dir { perm; entries }, kind ->
      (match kind with
      | Some (`Directory, was) ->
          if (not (Int.equal was perm)) && not (String.equal path "") then
            B.chmod bv ~follow:true ~perm path;
          B.read_dir bv path
          |> List.iter (fun name ->
              if not (List.mem_assoc name entries) then
                remove_at owner (Eio_fs_path.append path name))
      | _ ->
          remove_at owner path;
          B.mkdir bv ~perm path);
      List.iter
        (fun (name, child) ->
          restore_at owner (Eio_fs_path.append path name) child)
        entries

let restore_root owner path = function
  | Dir _ as tree -> restore_at owner path tree
  | File _ | Link _ ->
      invalid_arg "Chaos.Crash: wrapped root is not a directory"

let locations ctl =
  Hashtbl.fold (fun _ fs acc -> (fs, fs.owner, fs.rel) :: acc) ctl.files []

let root ctl =
  match ctl.base with
  | Some (base, path) -> (box_dir (base :> Eio.Fs.dir_ty r), path)
  | None -> invalid_arg "Chaos.Crash: controller was never wrapped"

(* A journal path as the model records it: root-relative, '/'-separated, ""
   for the root itself. A barrier names its directory in whatever spelling
   the caller had -- [Filename.dirname] answers "." for a root-level file,
   and a subtree prefix leaves a trailing slash -- so every path reaching the
   journal is reduced to one key first. *)
let path_segments path =
  String.split_on_char '/' path
  |> List.filter (fun seg ->
      (not (String.equal seg "")) && not (String.equal seg "."))

let path_key path = String.concat "/" (path_segments path)

let parent_key path =
  match List.rev (path_segments path) with
  | [] -> ""
  | _ :: up -> String.concat "/" (List.rev up)

(* The journal names an entry as the base directory resource sees it: the path
   {!wrap} was handed, with the entry below it. The durable image is a
   snapshot rooted at that same path, so indexing the image means dropping the
   root's own segments first. A path that is not under the root -- a rename
   out of the wrapped tree -- has no place in the image at all. *)
let tree_path ~root path =
  let rec strip root segs =
    match (root, segs) with
    | [], segs -> Some segs
    | r :: root, s :: segs when String.equal r s -> strip root segs
    | _ -> None
  in
  strip root (path_segments path)

let rec tree_find tree segs =
  match (tree, segs) with
  | _, [] -> Some tree
  | (File _ | Link _), _ -> None
  | Dir { entries; _ }, name :: rest -> (
      match List.assoc_opt name entries with
      | Some child -> tree_find child rest
      | None -> None)

(* [tree_replace tree segs node] is [tree] with the entry at [segs] set to
   [node], or freed when [node] is [None]. A path whose parent the tree does
   not hold, or holds as something other than a directory, leaves the tree
   untouched: the entry went with the directory that was to hold it. Entries
   stay sorted, as [snapshot_at] leaves them. *)
let rec tree_replace tree segs node =
  match (tree, segs) with
  | _, [] -> tree
  | (File _ | Link _), _ -> tree
  | Dir d, [ name ] ->
      let entries = List.remove_assoc name d.entries in
      let entries =
        match node with
        | None -> entries
        | Some child -> (name, child) :: entries
      in
      let entries =
        List.sort (fun (a, _) (b, _) -> String.compare a b) entries
      in
      Dir { d with entries }
  | Dir d, name :: rest -> (
      match List.assoc_opt name d.entries with
      | None -> tree
      | Some child ->
          let child = tree_replace child rest node in
          let entries =
            List.map
              (fun (n, c) -> if String.equal n name then (n, child) else (n, c))
              d.entries
          in
          Dir { d with entries })

let apply_delta tree delta =
  List.fold_left
    (fun tree (segs, node) -> tree_replace tree segs node)
    tree delta

(* The paths one directory operation touched: its own, and for a rename the
   destination as well, since a rename frees one name and fills another. *)
let delta_of ~root ~tree ~path ~kind =
  let paths =
    match kind with Rename { dest } -> [ path; dest ] | _ -> [ path ]
  in
  List.filter_map
    (fun p ->
      match tree_path ~root p with
      | None -> None
      | Some segs -> Some (segs, tree_find tree segs))
    paths

let metadata_unsynced ~path ~kind ~seq =
  { path; kind; offset = 0; length = 0; seq }

let record_metadata ctl ~path ~kind =
  ctl.seq <- ctl.seq + 1;
  let owner, root_path = root ctl in
  let meta = metadata_unsynced ~path ~kind ~seq:ctl.seq in
  let tree = snapshot_at owner root_path in
  let delta = delta_of ~root:(path_segments root_path) ~tree ~path ~kind in
  ctl.metadata <-
    { meta; tree; delta; locations = locations ctl } :: ctl.metadata

let commit_metadata ctl =
  let owner, root_path = root ctl in
  ctl.durable_tree <- Some (snapshot_at owner root_path);
  ctl.durable_locations <- locations ctl;
  ctl.metadata <- []

(* The root-relative paths the model holds a change pending for: each
   journal entry's, a rename's destination with its source, and each file's
   with unsynced data. *)
let pending_paths ctl =
  match ctl.base with
  | None -> fun _ -> false
  | Some (_, root_path) ->
      let root = path_segments root_path in
      let paths = Hashtbl.create 16 in
      let add path =
        Option.iter
          (fun segs -> Hashtbl.replace paths segs ())
          (tree_path ~root path)
      in
      List.iter
        (fun e ->
          add e.meta.path;
          match e.meta.kind with Rename { dest } -> add dest | _ -> ())
        ctl.metadata;
      List.iter (fun e -> add e.efs.rel) ctl.log;
      Hashtbl.mem paths

(* The proper prefixes of [segs], outermost first: the directories above
   the entry it names. *)
let above segs =
  let rec go acc pre = function
    | [] | [ _ ] -> List.rev acc
    | s :: rest ->
        let pre = pre @ [ s ] in
        go (pre :: acc) pre rest
  in
  go [] [] segs

(* [tree] with [node] at [segs], each of [dirs] placed first where [tree]
   holds nothing. *)
let graft ~dirs segs node tree =
  let tree =
    List.fold_left
      (fun tree (pre, dir) ->
        match tree_find tree pre with
        | None -> tree_replace tree pre (Some dir)
        | Some _ -> tree)
      tree dirs
  in
  tree_replace tree segs node

let adopt_at ctl (Base_dir ((module B), bv) as owner) ~root_path ~pending path
    segs =
  let node =
    match snapshot_at owner path with
    | tree -> Some tree
    | exception e when is_gone e -> None
  in
  let dir pre =
    let at = Eio_fs_path.append root_path (String.concat "/" pre) in
    match B.stat bv ~follow:false at with
    | { kind = `Directory; perm; _ } -> Some (pre, Dir { perm; entries = [] })
    | _ | (exception Eio.Io _) -> None
  in
  let dirs =
    List.filter_map
      (fun pre -> if pending pre then None else dir pre)
      (above segs)
  in
  let place = graft ~dirs segs node in
  ctl.durable_tree <- Option.map place ctl.durable_tree;
  ctl.metadata <-
    List.map (fun e -> { e with tree = place e.tree }) ctl.metadata

(* Under [Kept], the store at a path the model holds nothing pending for is
   the outside writers', durable as they leave it. [adopt ctl paths] runs
   before the wrapper changes [paths]: the entry the store holds at each
   such path, and each directory above it the model has not heard of, enter
   the durable image and every pending entry's, so that the model's own
   change starts from what the store held there, and a barrier on a
   directory an outside writer made commits what the wrapper put in it. *)
let adopt ctl paths =
  match (ctl.outside, ctl.base) with
  | Dropped, _ | Kept, None -> ()
  | Kept, Some (_, root_path) ->
      let owner, _ = root ctl in
      let root = path_segments root_path in
      let pending = pending_paths ctl in
      List.iter
        (fun path ->
          match tree_path ~root path with
          | None | Some [] -> ()
          | Some segs when pending segs -> ()
          | Some segs -> adopt_at ctl owner ~root_path ~pending path segs)
        paths

(* The image under [Kept]: at a path the model holds a change pending for,
   what [model] holds there; at any other, what the store holds once the
   outside writers have stopped. *)
let rec outside_entry ~pending ~model segs store =
  if pending segs then tree_find model segs
  else
    match store with
    | None | Some (File _ | Link _) -> store
    | Some (Dir { perm; entries }) ->
        Some (outside_dir ~pending ~model segs ~perm entries)

and outside_dir ~pending ~model segs ~perm entries =
  let model_names =
    match tree_find model segs with
    | Some (Dir d) -> List.map fst d.entries
    | Some (File _ | Link _) | None -> []
  in
  let entries =
    List.sort_uniq String.compare (List.map fst entries @ model_names)
    |> List.filter_map (fun name ->
        outside_entry ~pending ~model (segs @ [ name ])
          (List.assoc_opt name entries)
        |> Option.map (fun tree -> (name, tree)))
  in
  Dir { perm; entries }

(* fsync(2) on a directory commits that directory's entries and nothing else:
   the journal entries whose recorded path names a child of [dir]. A model
   that commits the journal whole cannot tell the two apart.

   Those entries are not in general a journal prefix, so no snapshot can
   become the durable image. The image advances by replaying the committed
   entries' deltas, and the entries left pending are rebased onto the result:
   [do_crash] reads the last
   surviving entry's snapshot, so that snapshot must hold everything already
   durable at the moment of the crash.

   An entry of a directory whose own entry is not durable cannot be durable
   either -- after the power cut there is no directory to hold it -- so a
   barrier on such a directory commits nothing. A rename committed through its
   source's directory lands the same way round: [apply_delta] drops the half
   whose parent the durable image does not hold. *)
let commit_dir ctl ~dir =
  match (ctl.base, ctl.durable_tree) with
  | None, _ | _, None -> ()
  | Some (_, root_path), Some durable -> (
      let root = path_segments root_path in
      let in_image =
        match tree_path ~root dir with
        | None -> None
        | Some segs -> tree_find durable segs
      in
      let dir = path_key dir in
      match in_image with
      | None | Some (File _ | Link _) -> ()
      | Some (Dir _) -> (
          let committed, pending =
            List.partition
              (fun e -> String.equal (parent_key e.meta.path) dir)
              (List.rev ctl.metadata)
          in
          match committed with
          | [] -> ()
          | _ :: _ ->
              let durable =
                List.fold_left
                  (fun tree e -> apply_delta tree e.delta)
                  durable committed
              in
              ctl.durable_tree <- Some durable;
              ctl.durable_locations <- locations ctl;
              (* A rebased entry's image holds every durable file, so it
                 names each one to rewrite, a file made after the entry was
                 recorded included, at the name it has now: an entry's own
                 location of a file since moved, or of one another file
                 since replaced at its name, names stale bytes. *)
              let with_durable own =
                ctl.durable_locations
                @ List.filter
                    (fun (fs, _, rel) ->
                      not
                        (List.exists
                           (fun (fs', _, rel') ->
                             fs' == fs || String.equal rel' rel)
                           ctl.durable_locations))
                    own
              in
              let _, rebased =
                List.fold_left
                  (fun (tree, acc) e ->
                    let tree = apply_delta tree e.delta in
                    ( tree,
                      { e with tree; locations = with_durable e.locations }
                      :: acc ))
                  (durable, []) pending
              in
              ctl.metadata <- rebased))

(* A file the wrapper first meets on an open that finds it on disk was created
   by nothing the model recorded, so its name is part of every image that
   holds a regular file at its path: the durable one and each pending entry's.
   Locating it there lets a crash rewrite it with what it synced. *)
let locate_preexisting ctl ((_, _, rel) as location) =
  match ctl.base with
  | None -> ()
  | Some (_, root_path) ->
      let holds tree =
        match tree_path ~root:(path_segments root_path) rel with
        | None -> false
        | Some segs -> (
            match tree_find tree segs with
            | Some (File _) -> true
            | Some (Dir _ | Link _) | None -> false)
      in
      (match ctl.durable_tree with
      | Some tree when holds tree ->
          ctl.durable_locations <- location :: ctl.durable_locations
      | Some _ | None -> ());
      ctl.metadata <-
        List.map
          (fun e ->
            if holds e.tree then { e with locations = location :: e.locations }
            else e)
          ctl.metadata

(* The writes the policy keeps, in the order a crash applies them. *)
let data_survivors ctl =
  (* The log is newest first. *)
  let ordered = List.rev ctl.log in
  match ctl.policy with
  | Drop_unsynced -> []
  | Survive pred -> List.filter (fun e -> pred (unsynced_of_entry e)) ordered
  | Reorder_unsynced seed ->
      let rng = Random.State.make [| seed |] in
      let kept = List.filter (fun _ -> Random.State.bool rng) ordered in
      shuffle rng kept

(* The directory operations the policy keeps: always a prefix of program
   order. *)
let metadata_survivors ctl =
  let ordered_metadata = List.rev ctl.metadata in
  let rec take_prefix pred = function
    | x :: xs when pred x -> x :: take_prefix pred xs
    | _ -> []
  in
  match ctl.policy with
  | Drop_unsynced -> []
  | Survive pred -> take_prefix (fun e -> pred e.meta) ordered_metadata
  | Reorder_unsynced seed ->
      (* Arbitrary salt for the reorder RNG. Written as a shift so the
         32-bit "META" value (0x4d455441) is not an int literal that
         overflows a 31-bit int (js_of_ocaml, wasm_of_ocaml); the 64-bit
         value, and so the fault-injection sequence, is unchanged. *)
      let salt = (0x4d45 lsl 16) lor 0x5441 in
      let rng = Random.State.make [| seed; salt |] in
      take_prefix (fun _ -> Random.State.bool rng) ordered_metadata

(* The tree the crash leaves under the root, with the file locations it
   holds, and which of them the crash rewrites. *)
let crash_tree ctl ~owner ~root_path =
  let tree, locs =
    match List.rev (metadata_survivors ctl) with
    | e :: _ -> (e.tree, e.locations)
    | [] -> (
        match ctl.durable_tree with
        | Some tree -> (tree, ctl.durable_locations)
        | None -> assert false)
  in
  match ctl.outside with
  | Dropped -> (tree, locs, fun _ -> true)
  | Kept -> (
      let pending = pending_paths ctl in
      let root = path_segments root_path in
      let rewrites rel =
        match tree_path ~root rel with
        | Some segs -> pending segs
        | None -> false
      in
      match snapshot_at owner root_path with
      | Dir { perm; entries } ->
          (outside_dir ~pending ~model:tree [] ~perm entries, locs, rewrites)
      | File _ | Link _ ->
          invalid_arg "Chaos.Crash: wrapped root is not a directory")

(* Each tracked file the crash rewrites gets its durable bytes and the
   surviving writes on it. *)
let rewrite_files ~rewrites survivors locs =
  List.iter
    (fun (fs, owner, rel) ->
      if rewrites rel then
        let changes =
          List.filter_map
            (fun e -> if e.efs == fs then Some e.change else None)
            survivors
        in
        let content = List.fold_left apply (copy_cs fs.durable) changes in
        let (Base_dir ((module B), bv)) = owner in
        match B.stat bv ~follow:false rel with
        | { kind = `Regular_file; _ } ->
            fs.owner <- owner;
            fs.rel <- rel;
            rewrite fs content
        | _ | (exception Eio.Io _) -> ())
    locs

(* The image is rebuilt whole even in a fiber being cancelled, as the one
   whose operation cuts the power often is. *)
let do_crash ctl =
  if not ctl.crashed then begin
    ctl.crashed <- true;
    Eio.Cancel.protect @@ fun () ->
    ctl.stopped ();
    let survivors = data_survivors ctl in
    let owner, root_path = root ctl in
    let tree, locs, rewrites = crash_tree ctl ~owner ~root_path in
    restore_root owner root_path tree;
    rewrite_files ~rewrites survivors locs
  end

(* Advance the durability op counter and fire the configured auto-trigger. *)
let bump ctl fs ~kind ~offset ~len =
  ctl.ops <- ctl.ops + 1;
  let fire =
    match ctl.trigger with
    | Manual -> false
    | Nth_op n -> ctl.ops >= n
    (* A write records no journal entry, so the entry [After_dir_op] names
       cannot be this op. *)
    | After_dir_op _ | After_nth_dir_op _ -> false
    | After_write { path; file_offset } ->
        (match kind with `Write -> true | `Sync -> false)
        && String.equal path fs.rel && offset <= file_offset
        && file_offset < offset + len
  in
  if fire && not ctl.crashed then do_crash ctl

(* [After_dir_op] fires here -- after [record_metadata], before anything can
   commit the entry -- inside the window a directory operation with no barrier
   leaves open. Kind and path are matched as the journal records them. *)
let bump_metadata ctl ~path ~kind =
  ctl.ops <- ctl.ops + 1;
  let fire =
    match ctl.trigger with
    | Manual | After_write _ -> false
    | Nth_op n -> ctl.ops >= n
    | After_dir_op { kind = k; path = p } ->
        equal_op_kind k kind && String.equal p path
    | After_nth_dir_op { n; kind = k; path = p } ->
        equal_op_kind k kind && String.equal p path
        && begin
          ctl.dir_matches <- ctl.dir_matches + 1;
          ctl.dir_matches = n
        end
  in
  if fire && not ctl.crashed then do_crash ctl

(* One record backs both file wrappers. [cfs] is present exactly for a
   read-write file (the tracked durability state); reads work on either. *)
type cfile = {
  ctl : t;
  cfs : fstate option;
  cro : Eio.File.ro_ty r;
  crw : Eio.File.rw_ty r option;
  cpos : int ref;
}

let guard cf = if cf.ctl.crashed then raise_power_lost ()
let fstate_of cf = match cf.cfs with Some fs -> fs | None -> assert false
let writable cf = match cf.crw with Some rw -> rw | None -> assert false

module Cro_impl = struct
  type t = cfile

  let read_methods = []

  let single_read cf buf =
    guard cf;
    let got = Eio.Flow.single_read cf.cro buf in
    cf.cpos := !(cf.cpos) + got;
    got

  let pread cf ~file_offset bufs =
    guard cf;
    Eio.File.pread cf.cro ~file_offset bufs

  let stat cf = Eio.File.stat cf.cro
  let seek cf off cmd = Eio.File.seek cf.cro off cmd
  let close cf = close_resource cf.cro
end

(* fsync(2) flushes the file, whichever descriptor names it, so a barrier
   through a read-only handle commits the file as one through a read-write
   handle does. A file the model does not track was never written through
   the wrapper and is durable already. *)
let sync_ro cf fs =
  guard cf;
  match fs with
  | None -> ()
  | Some fs ->
      fs.durable <- read_all cf.cro;
      cf.ctl.log <- List.filter (fun e -> not (e.efs == fs)) cf.ctl.log;
      bump cf.ctl fs ~kind:`Sync ~offset:0 ~len:0

let wrap_cfile_ro ?fs ctl base : Eio.File.ro_ty r =
  let cf = { ctl; cfs = None; cro = base; crw = None; cpos = ref 0 } in
  Eio.Resource.T
    ( cf,
      Eio.Resource.handler
        (Eio.Resource.bindings (Eio.File.Pi.ro (module Cro_impl))
        @ [ Eio.Resource.H (Eio_fs_sync.File_sync, fun cf -> sync_ro cf fs) ])
    )

module Crw_impl = struct
  type t = cfile

  let read_methods = []

  let single_read cf buf =
    guard cf;
    let got = Eio.Flow.single_read cf.cro buf in
    cf.cpos := !(cf.cpos) + got;
    got

  let pread cf ~file_offset bufs =
    guard cf;
    Eio.File.pread cf.cro ~file_offset bufs

  let stat cf = Eio.File.stat cf.cro
  let seek cf off cmd = Eio.File.seek cf.cro off cmd
  let close cf = close_resource cf.cro

  let single_write cf bufs =
    guard cf;
    let fs = fstate_of cf in
    let got = Eio.Flow.single_write (writable cf) bufs in
    let off = !(cf.cpos) in
    clog_write cf.ctl fs ~offset:off (capture bufs got);
    cf.cpos := off + got;
    bump cf.ctl fs ~kind:`Write ~offset:off ~len:got;
    got

  let copy cf ~src = Eio.Flow.Pi.simple_copy ~single_write cf ~src

  let pwrite cf ~file_offset bufs =
    guard cf;
    let fs = fstate_of cf in
    let off = Optint.Int63.to_int file_offset in
    let got = Eio.File.pwrite_single (writable cf) ~file_offset bufs in
    clog_write cf.ctl fs ~offset:off (capture bufs got);
    bump cf.ctl fs ~kind:`Write ~offset:off ~len:got;
    got

  (* The sync barrier: the live content becomes durable and the file's pending
     changes leave the log, so a later crash can neither drop nor reorder
     them. It commits this file's data and nothing else -- the directory
     entries a name lives in are the metadata journal's business, committed by
     [sync_metadata] or a registered [Dir_sync], as fsync(2) divides them. *)
  let sync cf =
    guard cf;
    let fs = fstate_of cf in
    Eio.File.sync (writable cf);
    fs.durable <- read_all cf.cro;
    cf.ctl.log <- List.filter (fun e -> not (e.efs == fs)) cf.ctl.log;
    bump cf.ctl fs ~kind:`Sync ~offset:0 ~len:0

  let truncate cf len =
    guard cf;
    let fs = fstate_of cf in
    Eio.File.truncate (writable cf) len;
    clog_change cf.ctl fs (Truncate (Optint.Int63.to_int len));
    bump cf.ctl fs ~kind:`Write ~offset:0 ~len:0
end

let wrap_cfile_rw ctl fs base : Eio.File.rw_ty r =
  let state =
    {
      ctl;
      cfs = Some fs;
      cro = (base :> Eio.File.ro_ty r);
      crw = Some base;
      cpos = ref 0;
    }
  in
  let (Eio.Resource.T (bv, bops)) = base in
  rw_over (module Crw_impl) state bv bops

(* [droot] is the boxed directory the controller was wrapped over and
   [dprefix] this directory's path from it: tracked files are addressed
   through the long-lived root so a crash can rewrite them after any
   intermediate staging subtree is closed. [downs] is whether closing the
   wrapper closes [dbase]: a subdirectory opened through it is the wrapper's,
   the base given to {!wrap} stays its caller's. *)
type cdir = {
  dctl : t;
  dbase : Eio.Fs.dir_ty r;
  dboxed : boxed;
  droot : boxed;
  dprefix : string;
  downs : bool;
}

(* Expose the whole crash directory so a rename whose target is itself a
   crash directory reaches both its base (for the backend call) and its
   root-relative location (to rehome durability state). *)
type (_, _, _) Eio.Resource.pi +=
  | Crash_dir : ('t, 't -> cdir, [> `Crash_dir ]) Eio.Resource.pi

let base_dir (Eio.Resource.T (t, ops)) =
  Option.map (fun get -> (get t).dbase) (Eio.Resource.get_opt ops Crash_dir)

let crash_dir_hook :
    (t ->
    root:boxed ->
    prefix:string ->
    base:Eio.Fs.dir_ty r ->
    [ `Close | Eio.Fs.dir_ty ] r)
    ref =
  ref (fun _ ~root:_ ~prefix:_ ~base:_ -> assert false)

let is_trunc = function
  | `Or_truncate _ | `Exclusive _ -> true
  | `Never | `If_missing _ -> false

let perm_of_create = function
  | `Never -> 0o644
  | `If_missing p | `Or_truncate p | `Exclusive p -> p

(* Compose a path opened through a subtree with the subtree's own path from
   the wrap root. *)
let at prefix path = Eio_fs_path.append prefix path

let file_key (Base_dir ((module B), bv)) path =
  match B.native bv path with Some native -> native | None -> path

let path_is_at_or_under ~parent path =
  String.equal parent path
  ||
  let n = String.length parent in
  String.length path > n
  && String.equal (String.sub path 0 n) parent
  && path.[n] = '/'

let move_state ctl ~old_owner ~old_rel ~new_owner ~new_rel =
  let states = Hashtbl.fold (fun _ fs acc -> fs :: acc) ctl.files [] in
  Hashtbl.clear ctl.files;
  List.iter
    (fun fs ->
      let moved =
        fs.owner == old_owner && path_is_at_or_under ~parent:old_rel fs.rel
      in
      let replaced =
        fs.owner == new_owner && path_is_at_or_under ~parent:new_rel fs.rel
      in
      if moved then begin
        let suffix =
          String.sub fs.rel (String.length old_rel)
            (String.length fs.rel - String.length old_rel)
        in
        fs.owner <- new_owner;
        fs.rel <- new_rel ^ suffix;
        Hashtbl.replace ctl.files (file_key new_owner fs.rel) fs
      end
      else if replaced then
        ctl.log <- List.filter (fun e -> not (e.efs == fs)) ctl.log
      else Hashtbl.replace ctl.files (file_key fs.owner fs.rel) fs)
    states

(* After the crash nothing reaches the store: a killed process does nothing
   more, so every operation through the wrapper fails, a directory operation
   as a read or a write does. *)
let live d = if d.dctl.crashed then raise_power_lost ()

module Cdir_impl = struct
  type t = cdir

  let open_in d ~sw ~follow path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    let fs =
      Hashtbl.find_opt d.dctl.files (file_key d.droot (at d.dprefix path))
    in
    wrap_cfile_ro ?fs d.dctl (B.open_in bv ~sw ~follow path)

  (* The model's state of the file at [rel], made at its first open from what
     the base held there before, [prev]. *)
  let tracked d ~rel ~perm ~existed ~prev =
    let key = file_key d.droot rel in
    match Hashtbl.find_opt d.dctl.files key with
    | Some fs ->
        fs.perm <- perm;
        fs
    | None ->
        let fs = { owner = d.droot; rel; perm; durable = prev } in
        Hashtbl.replace d.dctl.files key fs;
        if existed then locate_preexisting d.dctl (fs, d.droot, rel);
        fs

  (* A file of the base, tracked as an open of [path] that creates and
     truncates nothing. *)
  let adopt_file d ~path file =
    live d;
    let rel = at d.dprefix path in
    adopt d.dctl [ rel ];
    let prev = read_existing d.dboxed path in
    let fs = tracked d ~rel ~perm:(perm_of_create `Never) ~existed:true ~prev in
    wrap_cfile_rw d.dctl fs (Eio_fs_sync.adopt (d.dbase, path) file)

  let open_out d ~sw ~follow ~append ~create path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    let rel = at d.dprefix path in
    adopt d.dctl [ rel ];
    let existed =
      match B.stat bv ~follow:false path with
      | _ -> true
      | exception Eio.Io _ -> false
    in
    let prev = read_existing d.dboxed path in
    let base = B.open_out bv ~sw ~follow ~append ~create path in
    let fs = tracked d ~rel ~perm:(perm_of_create create) ~existed ~prev in
    (* An unsynced truncation of pre-existing durable data is itself a change
       that a crash may lose. *)
    if is_trunc create && Cstruct.length prev > 0 then
      clog_change d.dctl fs (Truncate 0);
    if not existed then begin
      record_metadata d.dctl ~path:rel ~kind:Create;
      bump_metadata d.dctl ~path:rel ~kind:Create
    end;
    wrap_cfile_rw d.dctl fs base

  let open_subtree d ~sw path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    let sub = B.open_subtree bv ~sw path in
    !crash_dir_hook d.dctl ~root:d.droot ~prefix:(at d.dprefix path)
      ~base:(sub :> Eio.Fs.dir_ty r)

  let stat d ~follow path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    B.stat bv ~follow path

  let mkdir d ~perm path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    let rel = at d.dprefix path in
    adopt d.dctl [ rel ];
    B.mkdir bv ~perm path;
    record_metadata d.dctl ~path:rel ~kind:Mkdir;
    bump_metadata d.dctl ~path:rel ~kind:Mkdir

  let read_dir d path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    B.read_dir bv path

  let with_dir_entries d path fn =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    B.with_dir_entries bv path fn

  let unlink d path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    let rel = at d.dprefix path in
    adopt d.dctl [ rel ];
    B.unlink bv path;
    Hashtbl.remove d.dctl.files (file_key d.droot rel);
    record_metadata d.dctl ~path:rel ~kind:Unlink;
    bump_metadata d.dctl ~path:rel ~kind:Unlink

  let rmdir d path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    let rel = at d.dprefix path in
    adopt d.dctl [ rel ];
    B.rmdir bv path;
    record_metadata d.dctl ~path:rel ~kind:Rmdir;
    bump_metadata d.dctl ~path:rel ~kind:Rmdir

  let rename_with exclusive d old_path new_dir new_path =
    live d;
    let (Eio.Resource.T (nv, nops)) = new_dir in
    let target_cdir =
      Option.map (fun f -> f nv) (Eio.Resource.get_opt nops Crash_dir)
    in
    let target =
      match target_cdir with
      | Some cd -> cd.dbase
      | None -> (new_dir :> Eio.Fs.dir_ty r)
    in
    let (Base_dir ((module B), bv)) = d.dboxed in
    let old_rel = at d.dprefix old_path in
    (* A crash-wrapped target rehomes the file root-relative, so its rewrite
       does not depend on the target subtree staying open. *)
    let owner, rel =
      match target_cdir with
      | Some cd -> (cd.droot, at cd.dprefix new_path)
      | None -> (box_dir target, new_path)
    in
    adopt d.dctl
      (match target_cdir with
      | Some _ -> [ old_rel; rel ]
      | None -> [ old_rel ]);
    (match exclusive with
    | None -> B.rename bv old_path target new_path
    | Some backend ->
        Eio_fs_sync.Rename.exclusive backend (d.dbase, old_path)
          (target, new_path));
    (* A successful rename moves the durability identity with the file. If a
       tracked target was replaced, its pending writes no longer describe a
       reachable file and must not be replayed after a crash. *)
    move_state d.dctl ~old_owner:d.droot ~old_rel ~new_owner:owner ~new_rel:rel;
    let kind = Rename { dest = rel } in
    record_metadata d.dctl ~path:old_rel ~kind;
    bump_metadata d.dctl ~path:old_rel ~kind

  let rename d old_path new_dir new_path =
    rename_with None d old_path new_dir new_path

  let rename_exclusive d backend ~source ~target:(new_dir, new_path) =
    rename_with (Some backend) d source new_dir new_path

  let read_link d path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    B.read_link bv path

  let symlink ~link_to d path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    let rel = at d.dprefix path in
    adopt d.dctl [ rel ];
    B.symlink ~link_to bv path;
    let kind = Symlink { target = link_to } in
    record_metadata d.dctl ~path:rel ~kind;
    bump_metadata d.dctl ~path:rel ~kind

  let chmod d ~follow ~perm path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    B.chmod bv ~follow ~perm path

  let chown ~follow ?uid ?gid d path =
    live d;
    let (Base_dir ((module B), bv)) = d.dboxed in
    B.chown ~follow ?uid ?gid bv path

  (* A directory barrier commits the entries of the directory it names,
     exactly as the platform's directory fsync would, and the journal is
     asked root-relative so a barrier issued through a staging subtree still
     names the same directory. After the power cut it fails like every other
     operation. *)
  let sync_dir d path =
    if d.dctl.crashed then raise_power_lost ();
    commit_dir d.dctl ~dir:(at d.dprefix path)

  let native d path =
    let (Base_dir ((module B), bv)) = d.dboxed in
    B.native bv path

  let pp ppf d =
    let (Base_dir ((module B), bv)) = d.dboxed in
    Fmt.pf ppf "crash(%a)" B.pp bv

  include Eio_utils.Posix_path
end

let cdir_handler :
    ( cdir,
      [ `Dir | `Close | `Crash_dir | `Dir_sync | `Process_local ] )
    Eio.Resource.handler =
  Eio.Resource.handler
    [
      H (Eio.Fs.Pi.Dir, (module Cdir_impl));
      H (Eio.Resource.Close, fun d -> if d.downs then close_resource d.dbase);
      H (Crash_dir, fun d -> d);
      H (Eio_fs_sync.Rename.Exclusive, Cdir_impl.rename_exclusive);
      (* Who can open these files is the base's to say: the model tracks
         what is written through it and adds no opener of its own, so a
         caller weighing whether an in-process exclusion is the whole
         exclusion is weighing the storage underneath. *)
      H
        ( Eio_fs_sync.Process_local,
          fun d -> Eio_fs_sync.is_process_local d.dbase );
      H (Eio_fs_sync.Modeless, fun d -> Eio_fs_sync.is_modeless d.dbase);
      H (Eio_fs_sync.Dir_sync, fun d ~path -> Cdir_impl.sync_dir d path);
      H (Eio_fs_sync.Adopt, Cdir_impl.adopt_file);
    ]

let wrap_cdir ctl ~owns ~root ~prefix ~base : [ `Close | Eio.Fs.dir_ty ] r =
  (Eio.Resource.T
     ( {
         dctl = ctl;
         dbase = base;
         dboxed = box_dir base;
         droot = root;
         dprefix = prefix;
         downs = owns;
       },
       cdir_handler )
    :> [ `Close | Eio.Fs.dir_ty ] r)

let () =
  crash_dir_hook :=
    fun ctl ~root ~prefix ~base -> wrap_cdir ctl ~owns:true ~root ~prefix ~base

let v ?(policy = Drop_unsynced) ?(trigger = Manual) ?(outside = Dropped)
    ?(stops = ignore) () =
  {
    stopped = stops;
    policy;
    trigger;
    outside;
    base = None;
    files = Hashtbl.create 8;
    log = [];
    metadata = [];
    durable_tree = None;
    durable_locations = [];
    seq = 0;
    ops = 0;
    dir_matches = 0;
    crashed = false;
  }

let wrap ctl (base, path) =
  let base = (base :> Eio.Fs.dir_ty r) in
  ctl.base <- Some (base, path);
  let owner = box_dir base in
  ctl.durable_tree <- Some (snapshot_at owner path);
  ctl.durable_locations <- [];
  (wrap_cdir ctl ~owns:false ~root:(box_dir base) ~prefix:"" ~base, path)

let crash ctl = do_crash ctl
let is_crashed ctl = ctl.crashed

let sync_metadata ctl =
  if ctl.crashed then raise_power_lost ();
  commit_metadata ctl

let post_crash ctl =
  do_crash ctl;
  match ctl.base with
  | Some b -> b
  | None -> invalid_arg "Chaos.Crash.post_crash: controller was never wrapped"

let pp_unsynced ppf u =
  match u.kind with
  | Data -> Fmt.pf ppf "%s @%d+%d #%d" u.path u.offset u.length u.seq
  | Create -> Fmt.pf ppf "create %s #%d" u.path u.seq
  | Mkdir -> Fmt.pf ppf "mkdir %s #%d" u.path u.seq
  | Unlink -> Fmt.pf ppf "unlink %s #%d" u.path u.seq
  | Rmdir -> Fmt.pf ppf "rmdir %s #%d" u.path u.seq
  | Symlink { target } -> Fmt.pf ppf "symlink %s -> %s #%d" u.path target u.seq
  | Rename { dest } -> Fmt.pf ppf "rename %s -> %s #%d" u.path dest u.seq
