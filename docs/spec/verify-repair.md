# Verify and Repair

## The Proof of Possession Rule

The proof of possession rule ensures that metadata is never transferred without matching content to back it up. **The rule applies to full-layout remotes (cloud full and filesystem), not to bare-layout remotes.**

**Why the rule exists:** In a full-layout remote, binary files live at mutable paths that can drift -- files can be deleted, corrupted, or modified without updating metadata. The metadata in `.bit/index/` is just a *claim*. If that file is gone or changed, the claim is hollow. Pushing hollow claims means the remote has metadata that nobody can fulfill.

### Where the Rule Applies

```
Remote layout     Push verification        Pull verification
──────────────    ────────────────────     ──────────────────────
Full (cloud)      Verify local content     Verify remote content
Full (filesystem) Verify local content     Verify remote content
Bare (cloud)      Not needed (CAS)         Not needed (CAS)
Metadata          Not needed (no content)  Not needed (no content)
```

**Bare remotes are exempt** because CAS blobs are self-verifying by construction -- the blob filename *is* the content hash.

**Verification checks the working tree only.** When verifying, bit compares the actual working tree files against committed metadata. If a file is corrupted or missing, it is reported as an issue -- even if the correct blob exists in `.bit/cas/`. CAS is a *repair source*, not a verification shortcut. This ensures corruption is always surfaced rather than silently ignored.

```
Verification check:
  1. Does the working tree file match the committed metadata hash? → verified
  2. Otherwise?                                                    → issue reported
```

### Push Verification

1. Derive the diff set (files changed between the remote tracking ref and HEAD)
2. Verify only those files -- each must match committed metadata in the working tree
3. If verification fails, refuse to push (suggest `bit repair` to fix corrupted files first)
4. If verified, upload to remote CAS and sync readable paths, then push metadata

This is **diff-based verification**: only files being synced are checked, not the entire working tree. A repo with unrelated corrupted files can still push changes to healthy files.

### Pull Verification

1. Verify remote -- every binary file on the remote's readable tree must match metadata
2. If verification fails, refuse to pull (suggest `--accept-remote`, `--force`, or `--manual-merge`)
3. If verified, pull metadata then copy files from readable paths

### Verification Failure Messages

On push failure:
```
$ bit push
error: Working tree does not match metadata.
  Modified: data/model.bin (expected md5:a1b2..., got md5:f8e9...)
  Missing:  data/weights.bin
hint: Run 'bit verify' to see all mismatches.
hint: Run 'bit add' to update metadata, or 'bit restore' to restore files.
```

On pull failure:
```
$ bit pull
error: Remote files do not match remote metadata.
  Modified: data/model.bin (expected md5:a1b2..., got md5:c3d4...)
hint: Run 'bit --remote <name> verify' to see all mismatches.
hint: Run 'bit pull --accept-remote' to accept the remote's actual file state.
hint: Run 'bit push --force' to overwrite remote with local state.
```

### Verification Cost

Verification requires hashing every binary file, which means reading the entire working tree. **Verify always re-hashes all files** — it bypasses the scan cache to ensure corruption is detected even when mtime and size haven't changed (e.g., same-second overwrites). This is intentional: the cache is an optimization for `bit status` and `bit add`, but verify's purpose is to catch exactly the cases where the cache might lie.

**Remote verification cost by transport type:**
- **Cloud remotes (Google Drive, S3, etc.):** `rclone lsjson --hash` returns MD5 hashes as free metadata. Cheap.
- **Filesystem remotes:** Requires reading and hashing every binary file on the remote. Same cost as local.

---

## `bit verify`

Verifies local working tree files match their committed metadata. Uses a bandwidth-aware scan to hash files and compare against the committed state via `git diff`. Any difference means the file has been corrupted or modified since the last commit.

**Why scan + git diff (not direct file-vs-metadata comparison):** An earlier approach loaded metadata from `.bit/index/` on disk and compared file hashes against it. The problem: any command that scans the working directory (`bit status`, `bit add`, etc.) updates `.bit/index/` metadata to reflect current file state. If a file was corrupted and the user happened to run `bit status` first, the metadata would be updated to match the corrupted content -- and verification would pass. By comparing against the *committed* state in git, verification is immune to stale metadata.

**Verification steps:**
1. `Scan.scanWorkingDirWithAbort' True hashMode` -- hash files with bandwidth detection (force-rehash bypasses cache)
2. `Scan.writeMetadataFiles` -- update `.bit/index/` to match scan results
3. `git diff --name-only` in `.bit/index` repo -- find files whose metadata changed from HEAD
4. For each changed binary file: read committed metadata (`git show HEAD:<path>`) for expected hash/size, read filesystem metadata for actual hash/size -> `HashMismatch`
5. For each changed text file: report `HashMismatch`
6. For missing files: `git ls-tree -r HEAD` lists committed paths, check existence -> `Missing`

### Verbose Phase Output

```
Verifying local files...
Collecting files... 1247 found.
Checking cache... 0 cached, 1247 need hashing (12.3 GB).
Hashing: 23/1247 files, 156.3 MB / 12.3 GB (1%)      ← live progress bar (TTY only)
Hashed 1247 files (12.3 GB).                           ← final summary replaces bar
Comparing against committed metadata...
[OK] All 1247 files match metadata.
```

Note: verify always shows "0 cached" because it bypasses the hash cache to ensure correctness. The cache fast path ("All N files cached, no hashing needed") is only used by `bit status` and `bit add`.

### Bandwidth-Aware Hashing

1. **No cache check**: Verify always re-hashes all files (bypasses the mtime+size cache used by status/add).
2. **Threshold**: If total bytes are below 20 MB, skip bandwidth check and hash all files.
3. **Throughput measurement**: If >100 MB of uncached files remain, reads a 10 MB sample and estimates total time.
4. **Abort prompt**: If estimated time exceeds 60 seconds, prompts the user with option for size-only verification.
5. **Size-only fallback**: If the user declines, binary files are verified by size only -- same-size content corruption is not detected but covers the majority of real-world corruption (partial writes, truncation, failed transfers). Text files are small and are always compared in full.
6. **No terminal**: There is nobody to ask, so slow hashing falls back to size-only. The exit code stays 0 if sizes match.

A size-only result never looks like a full one: the summary says how many files were checked `by size only`, followed by a line such as `Checked sizes only (no terminal to ask); run 'bit verify --full' to hash.`

### Answering in Advance

These flags replace the questions, for scripts and scheduled jobs. They work with `bit --remote <name> verify` too.

| Flag | Effect |
|---|---|
| `--full` | Hash every file, no speed check and no question |
| `--size-only` | Compare binary files by size, no question |
| `--repair` | Repair issues without asking |
| `--no-repair` | Report issues and exit 1 without repairing |

`bit repair` accepts `--full` and `--size-only`. Contradictory or unknown flags are an error. Cloud remotes return hashes without reading files, so they are always checked by hash.

`BIT_SLOW_HASH_SECONDS` changes the 60-second limit (used by the tests to force the slow path).

### Error Display

- `[ERROR] Metadata mismatch: file.bin` -- hash differs
- `[ERROR] Size mismatch: file.bin` -- only size differs (shows expected/actual)
- `[ERROR] Missing: file.bin` -- file doesn't exist on disk

---

## `bit --remote <name> verify` / `bit --remote <name> repair`

Verifies a remote's files match committed metadata. Routes by remote type:

- **Filesystem remotes**: Scans the remote working directory using `Verify.verifyWithAbort` (same bandwidth-aware approach as local).
- **Cloud remotes**: Uses the already-fetched local bundle for committed metadata (no fetch during verify). Scans remote files via `rclone lsjson --hash` and compares.

When issues are found:
- `verify` prompts "Repair? [y/N]" on TTY, skips in non-interactive mode
- `repair` repairs automatically without prompting

---

## `bit repair`

Same as `bit verify` but repairs automatically without prompting. Searches all configured remotes for correct versions of corrupted or missing files.

**Content-addressable repair**: Files are matched by (hash, size), not by path. If `photos/song.mp3` is corrupted locally but `backup/song_copy.mp3` on a remote has the same hash and size, it will be used as the repair source.

**Repair sources:** local repo + all other configured remotes. Before planning, bit logs the sources:
```
Searching 2 source(s): local, 'gdrive'
```

**Repair is two-phase:**
1. **Text files:** Restored from git, then copied to the target. No other remotes needed.
2. **Binary files:** Content-addressable: (hash, size) -> (source, path). Target excluded from sources. After a successful binary copy, metadata is restored in `.bit/index/`.

**Unrepairable:** Binary issues with no (hash, size) match in any source are reported as "UNREPAIRABLE".

**Per-file progress**: Each repair copy shows live progress on TTY:
```
Repairing 3 file(s)...
  (1/3) data/model.bin from 'gdrive' — 45.2 MB / 120.0 MB (37%)
```

Remote-to-remote repairs use a single `rclone copyto` call -- rclone handles the routing directly.

---

## `bit hydrate`

Downloads missing files after a metadata-only pull. When a collaborator pulls from a metadata-only remote (GitHub, bare git repo), they get the full commit history and file metadata but no actual binary content. `bit hydrate <remote>` fills in the missing files from a content-bearing remote.

**Syntax:**

```
bit hydrate <remote>
```

Where `<remote>` is a content-bearing remote (layout `full` or `bare`) that has the binary files.

**Flow:**

1. **Cloud remotes:** Fetch the metadata bundle from the remote first (needed to resolve CAS chunk metadata), then sync all files from HEAD using the remote as the content source.
2. **Filesystem remotes:** Skip bundle fetch (git metadata is already local from the metadata-only pull), sync all files from HEAD directly.
3. Print `Hydrate complete.` on success.

**Implementation:** Hydrate delegates to `syncAllFilesFromHEAD` from `Bit/Rclone/Sync.hs`, which derives actions from `git diff` between an empty tree and HEAD, downloads CAS chunks (or whole blobs) from the remote, and reassembles files into the working directory. This handles both CDC-chunked and whole-blob files correctly.

**Idempotent:** Running `bit hydrate` a second time on an already-hydrated repo is a no-op — `syncAllFilesFromHEAD` detects that all files are already present and skips them.

**Error cases:**

- `bit hydrate` with no remote argument prints usage and exits 1.
- If the bundle fetch fails (cloud remotes), prints an error and exits 1.

**Relationship to `bit repair`:** Hydrate and repair solve different problems. Repair fixes corrupted or missing files in a repo that was previously complete — it searches all remotes for content-addressable matches. Hydrate populates a repo that was intentionally pulled without content (metadata-only pull). Hydrate always uses a single specified remote as the source.

---

## `bit fsck`

Runs `git fsck` on the internal metadata repository (`.bit/index`). Checks the integrity of the object store -- that all commits, trees, and blobs are valid and consistent. This is a passthrough to git's own integrity check. Use `bit verify` to check file integrity instead.
