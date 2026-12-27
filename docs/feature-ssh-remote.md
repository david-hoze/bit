# Feature request: a full remote on another computer, over SSH

Written 2026-12-27 (main at 10e1498), from trying to make two Linux computers on one cable each other's remotes.

## What's wanted

```sh
bit remote add laptop ssh://user@192.0.2.10/home/user/project
bit push laptop      # files and history
bit pull laptop
bit --remote laptop verify --full
```

The other side is an ordinary bit repository with its files in place, as with a filesystem remote: someone sitting there
can run `bit status`, `bit commit` and so on. The only thing the other computer needs is an SSH server (and bit and git,
see below). Nothing is mounted, and the computer that starts the push or pull needs no server of its own.

## Why today's remotes don't cover it

- **Filesystem**: needs the other computer's folder mounted here (sshfs, NFS, Samba), which means installing and running more
  programs. A mount can also be missing without anyone noticing. In a test, the mount had failed, and `bit push` found an empty local folder at the
  mount point, said "Remote is empty. Initializing..." and wrote the "backup" to the same disk as the original.
  `rclone mount` isn't a way round it: with bit on top of it, a push failed with an I/O error, and the git repository at
  the remote was left with a stale `main.lock` and no commits.
- **Cloud, through an rclone SFTP remote**: dumb storage, with a bundle and a file tree of its own. It isn't a repository one can work in, and
  can't be the other computer's existing one, so that computer needs room for a second copy.
- **Git (`ssh://`)**: history only, no files.

## What already works (tested read-only, 2026-12-27)

Both halves reach an existing bit repository on the other computer, with the user's normal SSH setup:

```sh
git ls-remote ssh://other/home/user/project/.bit/index refs/heads/main          # 0.3 s
rclone lsjson ':sftp,ssh="ssh other",shell_type=unix:project' --hash --recursive
```

- rclone's `ssh=` option uses the system's `ssh`, so `~/.ssh/config`, keys and known hosts all apply. Prefer it: rclone's
  built-in client with `known_hosts_file=~/.ssh/known_hosts` failed on a real file ("illegal base64 data").
- With `shell_type=unix`, MD5 is computed on the other computer, so a full check doesn't pull the files over the network.

## Suggested design

A new type, `RemoteSsh`, beside the four in `Bit/Device/Identity.hs`; `.bit/remotes/<name>` holds `type: ssh` and the target.

| Part | How |
|---|---|
| File sync | The existing rclone code, with the `:sftp,ssh=...:path` address in place of a path |
| Fetch history | `git fetch ssh://host/path/.bit/index` |
| Push history | See below; not `git push` to the checked-out branch |
| Verify | Hashes from `rclone lsjson --hash`, compared with the remote's own history |

**`remoteUrl` has two meanings now.** The filesystem code uses it both as rclone's address and as a local path
(`remotePath </> ".bit" </> "index"`, `Dir.doesDirectoryExist`, `Scan.scanWorkingDir`). Here the rclone address and the git address
differ, and there is no local path. `isFilesystemType` must therefore be False for it, and each place that branches
on it needs a look.

**Pushing the history.** `filesystemPushMetadata` (`Bit/Core/Push.hs`, line 169) runs `git pull --ff-only` at the remote,
from the local path. The other computer can't reach back, so:

1. `git push ssh://host/path/.bit/index main:refs/bit/incoming/<unique>` (a side ref, so the checked-out branch isn't touched);
2. over ssh, at the remote: `git merge --ff-only` of that ref, then the same steps as now (scan, `writeMetadataFiles`,
   `cleanOrphanMetadata`, `git add -u`), then delete the side ref.

Step 2 needs bit's own scan, so the simplest is a small internal command run there, such as `bit receive <ref>`. That needs bit on
both computers, in versions that fit: check it before any file is copied. A command run through ssh often doesn't have
`~/.local/bin` in its PATH (in the test, `ssh other bit` was "command not found"), so allow a setting for where bit is, like
git's `remote.<name>.receivepack`.

**First push** to a folder that's missing or empty: initialize it over ssh (`bit init`), as a filesystem remote does.

## Things to decide or watch

- **Which `ssh://` addresses are full remotes.** `docs/spec/metadata-remotes.md` says every `ssh://` address is a git remote. The code
  (`classifyRemotePath`) only matches `ssh://git@` or an address ending in `.git`; from reading it, `ssh://user@host/path` falls through and is
  taken for a local path. Suggestion: `ssh://git@...` and `*.git` stay git remotes, any other `ssh://` is a full one, and
  `--metadata-only` still gives history only. The document needs the same change.
- **Work not committed on the other computer.** Files are copied before the history, so a push could overwrite a file someone
  changed there. Check that the remote's working tree is clean first, and refuse unless `--force`.
- **An interrupted push.** Files may be there without their history. Running the push again must finish it.
- **The other computer is off or unreachable.** Fail within seconds with a clear message, and never treat it as an empty remote.
- **No questions in scripts.** Use `BatchMode=yes` when there's no terminal, so that a missing key fails rather than waits for a password.
- **Quoting.** Paths with spaces or quotes go through a remote shell and through rclone's address syntax.
- **Scope.** Unix on the other side is enough for a first version.

## Tests to add

- Push to a new folder, push again after a change, a rename and a deletion; then `bit status` and `bit verify --full` at the remote are clean.
- Commit at the remote, then pull it; histories that have split are refused on push, as for other remotes.
- An uncommitted change at the remote stops the push, and the file is unchanged.
- A wrong host or a stopped server: an error, and nothing created locally.
- The address rules above, without a network.

`ssh localhost` with a key of the test's own is enough for most of these.

## A smaller change, useful by itself

A **device** remote is already protected from a missing drive: it's found by the ID in its `.bit-store`, and without the drive
`resolveRemote` finds nothing. A **filesystem** remote is only a path. If it was pushed to before and its folder is now empty or missing,
the drive or the share most likely isn't mounted. bit knows it has pushed there (the tracking ref exists), so it could stop and say so
instead of initializing a new repository, unless the user passes a flag.

This matters more on Linux, because there USB drives and network shares never become device remotes. `detectStorageTypeLinux`
(`Bit/Device/Identity.hs`, line 266) ignores the volume it's given and always asks for the type of `/`, so everything counts as
`Physical`; and `isFixedDrive` (line 280) takes `Physical` for fixed, though a USB drive is physical too. `bit remote add` then takes the
fixed-drive way: no `.bit-store`, no ID. Three remotes added on Linux to a USB drive all have `type: filesystem`. So a drive that is mounted
at another path isn't found, and another drive mounted at the same path (the same label is enough) is taken for the first one. The README
says that drives are identified by UUID on any system. On Linux, `lsblk -no RM,HOTPLUG,TRAN` for the volume's disk would tell a
removable or USB drive from a fixed one.
