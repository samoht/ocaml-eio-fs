## unreleased

### Changed

- eio-fs is one library again. The in-memory filesystem is `Eio_fs.Fs`, fault injection and power cuts are `Eio_fs.Chaos`, and `eio-fs.sync` and `eio-fs.path` are public libraries. `eio-fs.mem`, `eio-fs.chaos`, `Eio_fs.Tree` and `Eio_fs.Sync` go; `Eio_fs.Nofollow` and `Eio_fs.Path` change shape (#28)
- `Eio_fs_unix.Lease.with_shared` opens an existing rendezvous read-only under `` ~create:`Never ``, and a shared lease or a look over a wrapped file is taken on the file beneath the wrapper (#28)
- Lookers in one process at the same held lease share one blocking kernel request, counted by `Eio_fs_unix.Lease.kernel_requests` (#28)
- A file `Eio_fs_unix.Inline.fs` opens to read reads on the calling thread, into the caller's buffer (#28)
- `Eio_fs_unix.with_lock` and the leases take `?mode`: a shared lock keeps out exclusive holders only. A hold names its file by device and inode (#28)
- A bounded publish copies through a buffer of the value's size rather than 128 KiB per value (#28)
- `Eio_fs_unix.statvfs` gives `f_bsize` as `transfer_size` (#28)
- The Windows CI job goes: `eio-fs.unix`'s stubs are POSIX only (#28)

### Added

- `Eio_fs_unix.link`, a hard link between two directory capabilities (#28)
- `Eio_fs_unix.Batch` as a module of its own, with `lstats` in overlapping hops, `remove` and `with_directory` (#28)
- `Eio_fs_sync.publish` takes a seed that creates its temporary, such as a clone (#28)
- `Eio_fs_unix.clone_files`, `publish_files` and `remove_files`, each one call on a system thread for a whole list (#28)
- `Eio_fs.Path.entry_kinds`, `stats`, `stats_of`, `stat_opt`, `save_each`, `load_each`, `unlink_each`, `head`, `read_at`, `remove_empty` and `pp_name`, and `Eio_fs.Nofollow.read` (#28)
- `Eio_fs_unix.grant_owners` and `granting`, which tries a refused call once more after `grant_owner` (#28)
- `Eio_fs_unix.set_times`, `mkfifo`, `access`, `realpath` and `open_terminal`, each beneath a directory capability (#28)
- `Eio_fs_unix.unix_error` and `error_message`, a failure's system call and reason (#28)
- `Eio_fs_unix.remove_tree ~keep_root` and `remove_tree_exn` (#28)
- `Eio_fs.Chaos.Crash.After_nth_dir_op`, a cut after the nth matching directory operation (#28)
- `Eio_fs_unix.Presence`, a process's presence in a file, and `Eio_fs_unix.held_dir` (#28)

### Fixed

- `Eio_fs_unix.extents` steps past bytes with no device address, such as XFS holes reported as data and delayed extents, rather than ending its answer there (#28)
- `Eio_fs.Nofollow` reads a file whose name a rename replaced during its path stat (#28)

## 0.2.0 (23/11/2026)

### Added

- `Eio_fs.Nofollow.run` is `read_file`'s bounded read for a file the caller opened another way (#13)
- `Eio_fs.Tree.allocated` is the bytes one entry allocates itself, without its descendants (#16)
- `Eio_fs.Sync.adopt` applies a directory's wrappers to a file the caller already holds, as an open through that directory would, without opening it again. A wrapper registers `Eio_fs.Sync.Adopt` to take part (#19)
- `Eio_fs_unix.await_record_lock` takes `?mode`: `` `Shared `` waits for a read lock, and `` `Exclusive ``, the default, for a write lock (#14)
- `Eio_fs_unix.clone_trees` clones several trees of one directory into another, all or none (#15)
- `Eio_fs_unix.Lease.await_free` waits for a lease's exclusive holder to release it and holds nothing while it waits, so it never holds off an exclusive take (#18)
- `Eio_fs_chaos.Fault.Cancel n` cancels a file's read or write `n` turns of the event loop in. The test fails if a byte reaches the buffer after the cancel, or if a write the cancel stopped stores any (#26)

### Fixed

- `Eio_fs_unix.extents` places bytes written and not yet synced: it raised `EOPNOTSUPP` for such a file on ext4 and returned no extent for those bytes on APFS. It writes the file back first, so a call costs a sync (#17)
- `eio-fs.unix` compiles on a system whose `lseek` has no `SEEK_DATA` or `SEEK_HOLE`, such as OpenBSD, where `seek_data` and `seek_hole` raise `ENOSYS` (#24)
- Closing the directory `Eio_fs_chaos.Private.Crash.wrap` returns leaves the base directory open: it closed a directory its caller still held (#20)

## 0.1.0 (21/11/2026)

Initial release.
