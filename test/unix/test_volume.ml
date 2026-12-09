(* eio_fs_unix.mli, volume_used: what the volume uses is something, and with
   what is free to it fits in the size statvfs gives, the volume's or, on
   APFS, its container's. Catches a figure of 0, or one that is the
   container's used space where the container holds several volumes. *)
let test_fits_its_container () =
  Eio_main.run @@ fun env ->
  let dir = Eio.Path.(Eio.Stdenv.fs env / Filename.get_temp_dir_name ()) in
  let used = Eio_fs_unix.volume_used dir in
  let s = Eio_fs_unix.statvfs dir in
  let total = Int64.mul s.total_blocks s.block_size in
  let available = Int64.mul s.available_blocks s.block_size in
  Alcotest.(check bool)
    (Fmt.str "%Ld bytes used" used)
    true
    (Int64.compare used 0L > 0);
  Alcotest.(check bool)
    (Fmt.str "%Ld used and %Ld free fit in %Ld" used available total)
    true
    (Int64.compare (Int64.add used available) total <= 0)

(* eio_fs_unix.mli, volume_used: on macOS the temporary directory is on the
   Data volume, in the APFS container that also holds the System volume, so
   what the Data volume uses and what the container has free leave out at
   least the System volume's gigabytes of the container's size. Catches the
   container's used space given as the volume's: on 2026-11-15 the band read
   a scratch volume using 3795673223168 bytes, statfs's blocks less its free
   blocks, the container's, where df and diskutil read 859.5 GB. *)
let test_not_its_container () =
  if Sys.file_exists "/System/Volumes/Data" then begin
    Eio_main.run @@ fun env ->
    let dir = Eio.Path.(Eio.Stdenv.fs env / Filename.get_temp_dir_name ()) in
    let used = Eio_fs_unix.volume_used dir in
    let s = Eio_fs_unix.statvfs dir in
    let total = Int64.mul s.total_blocks s.block_size in
    let available = Int64.mul s.available_blocks s.block_size in
    let others = Int64.sub total (Int64.add used available) in
    Alcotest.(check bool)
      (Fmt.str "%Ld used and %Ld free leave %Ld of %Ld to other volumes" used
         available others total)
      true
      (Int64.compare others (Int64.shift_left 1L 30) >= 0)
  end

(* eio_fs_unix.mli, space: what is free to a writer and what the volume
   uses, read together, the first statvfs's available blocks as one reads
   them a moment later, the second something, and the two fitting in the
   size statvfs gives. Catches a free figure that is not the available
   blocks', and a used one of 0. *)
let test_space () =
  Eio_main.run @@ fun env ->
  let dir = Eio.Path.(Eio.Stdenv.fs env / Filename.get_temp_dir_name ()) in
  let space = Eio_fs_unix.space dir in
  let s = Eio_fs_unix.statvfs dir in
  let total = Int64.mul s.total_blocks s.block_size in
  let available = Int64.mul s.available_blocks s.block_size in
  let gib = Int64.shift_left 1L 30 in
  Alcotest.(check bool)
    (Fmt.str "%Ld free, %Ld available a moment later" space.free available)
    true
    (Int64.compare (Int64.abs (Int64.sub space.free available)) gib < 0);
  Alcotest.(check bool)
    (Fmt.str "%Ld used and %Ld free fit in %Ld" space.used space.free total)
    true
    (Int64.compare space.used 0L > 0
    && Int64.compare (Int64.add space.used space.free) (Int64.add total gib)
       <= 0)

(* eio_fs_unix.mli, statvfs: the fragment size and the preferred transfer
   size are [f_frsize] and [f_bsize] as GNU coreutils' [stat -f] reads them
   (its %S and %s), on Linux, where that [stat] is the system's. Catches
   [transfer_size] read from [f_frsize] or left out, where the two differ. *)
let test_sizes () =
  if Sys.file_exists "/proc/self/mountinfo" then begin
    Eio_main.run @@ fun env ->
    let path = Filename.get_temp_dir_name () in
    let s = Eio_fs_unix.statvfs Eio.Path.(Eio.Stdenv.fs env / path) in
    let ic =
      Unix.open_process_args_in "stat" [| "stat"; "-f"; "-c"; "%S %s"; path |]
    in
    let line = input_line ic in
    ignore (Unix.close_process_in ic : Unix.process_status);
    Alcotest.(check string)
      "f_frsize and f_bsize" line
      (Fmt.str "%Ld %Ld" s.block_size s.transfer_size)
  end

let suite =
  ( "volume",
    [
      Alcotest.test_case "fragment and transfer sizes" `Quick test_sizes;
      Alcotest.test_case "space is free and used" `Quick test_space;
      Alcotest.test_case "used fits its container" `Quick
        test_fits_its_container;
      Alcotest.test_case "used is not the container's" `Quick
        test_not_its_container;
    ] )
