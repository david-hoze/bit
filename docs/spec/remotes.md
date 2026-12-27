# Remotes

## Remote Types and Device Resolution

bit supports five kinds of remotes:

- **Cloud remotes**: rclone-based (e.g., `gdrive:Projects/foo`). Identified by URL. Uses bundle + rclone sync.
- **Filesystem remotes**: Local/network paths (USB drives, network shares, local directories). Creates a **full bit repository** at the remote location.
- **Device remotes**: Removable/network drives identified by UUID + hardware serial (survives drive letter changes).
- **SSH remotes**: A bit repository on another computer (`ssh://user@host/path`), with its files in place. See [SSH Remotes](#ssh-remotes).
- **Git remotes**: Native git endpoints (GitHub, GitLab, Bitbucket, bare git repos). Metadata only -- syncs commit history without binary file content. See [Metadata-Only Remotes](metadata-remotes.md).

**UNC paths**: Under MINGW / Git Bash, UNC paths must use forward slashes (`//server/share/path`). The shell strips leading backslashes before bit receives the argument. bit normalizes forward-slash UNC paths and displays the canonical backslash form.

### Remote Config Format

Remote configs stored in `.bit/remotes/<name>` with typed format:
- `type: filesystem` (path lives only in git config as named remote)
- `type: cloud\ntarget: gdrive:Projects/foo` (rclone path for transport)
- `type: device\ntarget: black_usb:Backup` (device identity for resolution)
- `type: git\ntarget: git@github.com:user/repo.git\nlayout: metadata`
- `type: ssh\ntarget: ssh://user@host/path\nlayout: full`

### Cloud Remote Layout

Cloud remotes have a `layout` field that controls what is stored on the cloud:

- **`layout: full`** (default, backward compatible): Files at human-readable paths mirroring the working tree AND in CAS. Users can browse files in Google Drive / S3 / etc.
- **`layout: bare`**: Files only in CAS layout (`cas/<prefix>/<hash>`). Opaque to humans -- no browsable file tree.
- **`layout: metadata`**: Only git history is synced -- no binary file content is transferred. Used automatically for git remotes and optionally for cloud/filesystem remotes via `--metadata-only`.

**`bit remote add --bare`**: Sets `layout: bare`. Only valid for cloud remotes. Without `--bare`, cloud remotes default to `layout: full`.

**`bit remote add --metadata-only`**: Sets `layout: metadata`. Valid for cloud and filesystem remotes. `--bare` and `--metadata-only` are mutually exclusive.

**No cloud remote layout conversion.** Switching a remote between layouts is not supported. To change layout, create a new remote with the desired layout and push to it.

### Device Add Fallback

When adding a removable or network path, bit may prompt for a device name and write `.bit-store` at the volume root. If writing `.bit-store` fails (e.g. permission denied), the remote is added as path-only (RemoteFilesystem) -- device identity is not persisted.

### Git Remote Registration

All remote types get a **named git remote** inside `.bit/index/.git/`:

| Remote type | git remote URL | Example |
|---|---|---|
| Filesystem | `<remotePath>/.bit/index` | `/mnt/usb/project/.bit/index` |
| Cloud | `.git/bundles/<name>.bundle` (relative) | `.git/bundles/gdrive.bundle` |
| Device | `<resolved-path>/.bit/index` (updated at operation time) | `/mnt/usb/.bit/index` |
| Git | Direct URL to git endpoint | `git@github.com:user/repo.git` |
| SSH | `<target>/.bit/index` | `ssh://user@host/path/.bit/index` |

**Cloud vs filesystem/device**: For cloud, the git remote URL and bit's actual target serve different purposes. The git remote points to a local bundle file; bit's rclone target is in `.bit/remotes/<name>`. Rclone downloads the remote's bundle to the local file; then git fetches from that file. For filesystem/device, git talks directly to the remote repo -- no bundle staging.

---

## SSH Remotes

```
bit remote add laptop ssh://user@host/path/to/project
bit push laptop
```

The other side is an ordinary bit repository: someone there can use it as any other. That computer needs an SSH server, bit and git; this one needs rclone 1.64 or newer (for its `ssh` option). The other computer must run Unix.

**Addresses.** `ssh://[user@]host[:port]/path`. `/~/path` is relative to the home folder there; `%XX` stands for a byte, as in git. `ssh://git@...` and `*.git` are git remotes. The system's `ssh` makes every connection, so `~/.ssh/config`, keys and known hosts apply (put a special port, key or jump host there). Without a terminal, `BatchMode=yes` makes a missing key an error rather than a question. A computer that doesn't answer is given up after 10 seconds, and is never taken for an empty remote.

**Parts.**

| Part | How |
|---|---|
| Files | rclone, at `:sftp,ssh="ssh ...",shell_type=unix:<path>` (`remoteUrl`) |
| History | git, at `ssh://.../.bit/index` |
| What only bit can do there | `ssh host bit receive-push <version> <request>` (`Bit.Core.Receive`, `Bit.Ssh.Protocol`) |

The version is checked by the first request, before anything is written. bit is looked for in the `PATH` there, then in `~/.local/bin` and `~/.cabal/bin`; `bit config remote.<name>.bitpath <path>` says where it is otherwise.

**Push.**

1. `inspect`: is the folder empty, a repository, or something else? An empty or missing folder is initialized.
2. Fetch the history, and check that it's an ancestor, as for other remotes.
3. `git push` the commit to a side ref, `refs/bit/incoming/<commit>`: git can't update a branch that is checked out.
4. `plan`: the other side compares its *files as they are now* with that commit, and lists what to copy, move and delete. Files that differ from both its own last commit and the pushed one are uncommitted work: the push stops, unless forced. (Files that the pushed commit doesn't have either are left alone.)
5. `prepare` moves and deletes files; rclone copies the rest.
6. `finish`: the other side compares again. If every file is as in the pushed commit, it moves its branch there. Otherwise its history stays as it was.

Each request names the commit the branch must be at, so a commit made there during the push stops it. A push that is cut off is finished by running it again: files that arrived are no longer in the plan.

Files are sent as they are on disk. One that has to be sent, but has changes here that aren't committed, stops the push. Both sides must see the same files as binary: `.bitbinary` is pushed, but the settings in `.bit/` (text size, hash algorithm, `.bit/force-binary`) are each repository's own.

`push --metadata-only` is refused: the history there would name files that aren't there. CAS blobs are not uploaded.

**Pull** has the other side compare its files with its last commit first, as for a filesystem remote. **`--remote <name> verify`** does the same with every file hashed there, so no file crosses the network.

---

## Remote State Classification

Before push or fetch, the implementation classifies the remote with `classifyRemoteState`: it lists the remote at **depth 2**, then interprets the result purely:

- **StateEmpty** -- No items. Push will create and initialize the remote -- but if a filesystem or SSH remote was used before (its tracking ref exists), push stops, since its drive is probably not mounted. `push --init` starts a new repository anyway. Fetch/pull abort with "Remote is empty. Run 'bit push' first."
- **StateValidBit** -- Any of: path `.bit/bit.bundle`, path `.bit/index`, any path with prefix `.bit/`, or name `.bit`. A `cas/` directory alongside `.bit/` also indicates a valid bit remote. Push and fetch proceed.
- **StateNonBitOccupied** -- Otherwise; up to 3 paths are shown. Push and fetch abort with "The remote path is not empty and not a bit repository."
- **StateNetworkError** -- Network error during classification.

---

## Upstream Tracking (Git-Standard Behavior)

**IMPORTANT**: bit follows git's upstream tracking conventions exactly:

1. **`bit remote add <name> <url>` does NOT set upstream** -- unlike old bit behavior, adding a remote (even "origin") does not auto-configure `branch.main.remote`. This matches git.

2. **`bit push -u <remote>` sets upstream** -- the `-u` / `--set-upstream` flag pushes and configures `branch.main.remote = <remote>` in one operation.

3. **Commands accept explicit remote names**:
   - `bit push <remote>` -- push to named remote (no tracking change)
   - `bit pull <remote>` -- pull from named remote (no tracking change)
   - `bit fetch <remote>` -- fetch from named remote (no tracking change)

4. **Default remote selection**:
   - If `branch.main.remote` is set, it's used as the default
   - If not set, **`bit push` requires explicit remote** (no fallback)
   - If not set, **`bit pull` requires explicit remote** (no fallback)
   - If not set and "origin" exists, **`bit fetch` uses it as fallback** (git-standard -- fetch is read-only)
   - If neither upstream nor "origin", commands fail with error suggesting `bit push <remote>` or `bit push -u <remote>`

5. **First pull does NOT set upstream**: When pulling for the first time (unborn branch), `checkoutRemoteAsMain` uses `git checkout -B main --no-track`. Users must use `bit push -u <remote>` to explicitly configure tracking.

6. **Internal git remote vs upstream tracking**: bit's internal git repo has a remote named "origin" (used for fetching refs from bundles), but this is distinct from upstream tracking config (`branch.main.remote`). The internal remote is set up automatically; upstream tracking is never automatic.
