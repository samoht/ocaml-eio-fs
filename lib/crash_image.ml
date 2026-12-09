open! Hermetic
open Eio.Std

let copy_cs c =
  let n = Cstruct.length c in
  let b = Cstruct.create n in
  Cstruct.blit c 0 b 0 n;
  b

(* Blit [src] into [dst] at [offset], growing (and zero-filling any hole) when
   the write runs past the current end. *)
let grow_blit dst ~offset src =
  let src_len = Cstruct.length src in
  let need = offset + src_len in
  let cur = Cstruct.length dst in
  if need <= cur then (
    Cstruct.blit src 0 dst offset src_len;
    dst)
  else begin
    let b = Cstruct.create need in
    Cstruct.blit dst 0 b 0 cur;
    Cstruct.blit src 0 b offset src_len;
    b
  end

let resize buf n =
  let cur = Cstruct.length buf in
  if n = cur then buf
  else if n < cur then Cstruct.sub buf 0 n
  else begin
    let b = Cstruct.create n in
    Cstruct.blit buf 0 b 0 cur;
    b
  end

(* An independent copy of the first [n] bytes offered by [bufs]. The caller's
   buffers may be reused after the write returns, so the log must not alias
   them. *)
let capture bufs n =
  let b = Cstruct.create n in
  let rec go dst = function
    | [] -> ()
    | x :: xs ->
        let take = min (Cstruct.length x) (n - dst) in
        if take > 0 then Cstruct.blit x 0 b dst take;
        let dst = dst + take in
        if dst < n then go dst xs
  in
  go 0 bufs;
  b

(* Seeded Fisher-Yates: same seed and same list yield the same permutation. *)
let shuffle rng lst =
  let a = Array.of_list lst in
  for i = Array.length a - 1 downto 1 do
    let j = Random.State.int rng (i + 1) in
    let tmp = a.(i) in
    a.(i) <- a.(j);
    a.(j) <- tmp
  done;
  Array.to_list a

(* The bytes of [ro] up to its end as the reads find it. Another process may
   rewrite the file while it is read, so the size [stat] answers sizes the
   first buffer only: what is read is one of the images the rewrite passes
   through, whole or torn. *)
let read_all (ro : Eio.File.ro_ty r) =
  let size = Optint.Int63.to_int (Eio.File.stat ro).size in
  let rec loop buf off =
    let buf =
      if off < Cstruct.length buf then buf
      else resize buf (max 4096 (2 * Cstruct.length buf))
    in
    match
      Eio.File.pread ro ~file_offset:(Optint.Int63.of_int off)
        [ Cstruct.sub buf off (Cstruct.length buf - off) ]
    with
    | got -> loop buf (off + got)
    | exception End_of_file -> Cstruct.sub buf 0 off
  in
  loop (Cstruct.create (max size 1)) 0

(* [Write] carries a copy of the committed bytes so a crash can replay the
   survivors onto the durable baseline. *)
type change = Write of { offset : int; data : Cstruct.t } | Truncate of int

let apply buf = function
  | Write { offset; data } -> grow_blit buf ~offset data
  | Truncate n -> resize buf n
