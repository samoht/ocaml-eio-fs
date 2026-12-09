## unreleased

### Breaking

- eio-fs is one library: the in-memory filesystem is `Eio_fs.Fs`, fault injection `Eio_fs.Chaos`, and `eio-fs.sync` and `eio-fs.path` are public. `eio-fs.mem`, `eio-fs.chaos`, `Eio_fs.Tree` and `Eio_fs.Sync` are removed and `Eio_fs.Nofollow` and `Eio_fs.Path` change shape; code on them moves to `Eio_fs.Fs`, `Eio_fs.Chaos` and `Eio_fs_sync`. Windows is no longer built (#29)

### Added

- `Eio_fs_unix.Batch`, with `lstats` swept in overlapping hops, `remove` and `with_directory` (#31)
- `Eio_fs_unix.link`, a hard link between two directory capabilities (#34)
- `Eio_fs_sync.publish` takes a seed that creates its temporary, such as a clone, and a bounded copy no longer allocates 128 KiB per value (#35)
- `Eio_fs_unix.clone_files`, `publish_files` and `remove_files`, each one call on a system thread for a whole list (#36)
- `Eio_fs.Path.entry_kinds`, `stats`, `stats_of`, `stat_opt`, `save_each`, `load_each`, `unlink_each`, `head`, `remove_empty` and `pp_name`, and `Eio_fs.Nofollow.read` and `read_at` (#37)
- `Eio_fs_unix.grant_owners`, and `granting`, which tries a refused call once more after `grant_owner` (#39)
- `Eio_fs_unix.with_lock` and the leases take `?mode` for a shared lock, a hold names its file by device and inode, and `?stamp` prepares a lease's contents once it is acquired (#40)
- `Eio_fs_unix.set_times`, `mkfifo`, `access`, `realpath` and `open_terminal`, each beneath a directory capability, and `statvfs`'s `transfer_size` (#41)
- `Eio_fs_unix.unix_error` and `error_message`, the system call and reason of a failure (#42)
- `Eio_fs_unix.remove_tree ~keep_root` and `remove_tree_exn`, which raises a refused removal (#43)
- `Eio_fs.Chaos.Crash.After_nth_dir_op`, a cut after the nth matching directory operation (#44)
- `Eio_fs_unix.Presence`, a process's presence in a file, and `Eio_fs_unix.held_dir` (#45)

### Changed

- `Eio_fs_unix.Lease.with_shared` opens an existing rendezvous read-only, a shared lease over a wrapped file is taken on the file beneath, and lookers at one held lease share one kernel request (`Lease.kernel_requests`) (#32)
- A file `Eio_fs_unix.Inline.fs` opens to read reads on the calling thread, straight into the caller's buffer (#33)

### Fixed

- `Eio_fs_unix.extents` steps past bytes with no device address, such as an XFS hole reported as data or a delayed extent, rather than ending its answer there (#30)
- `Eio_fs.Nofollow` reads a file whose name a rename replaced during its path stat, rather than refusing a file of no link (#38)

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
