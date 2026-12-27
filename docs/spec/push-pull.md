# Push and Pull

## Remote Synchronization (Two-Phase, Action-Based)

### Key Insight: Diff-Based Sync, Not Blind Sync

We do **NOT** use `rclone sync`. Instead:

1. Compute diff between current state and desired state
2. Generate minimal action list (Copy, Move, Delete)
3. Execute actions via rclone

This saves bandwidth. For example: renaming a 1GB file becomes `rclone moveto` instead of delete + upload.

### Sync Order (CRITICAL)

**On Push:**
1. **First**: Sync files via rclone (content must exist before metadata claims it does)
2. **Then**: Push metadata bundle via rclone

**On Pull:**
1. **First**: Fetch metadata bundle via rclone
2. **Then**: Git operation (merge or checkout) updates `.bit/index/`
3. **Then**: Mirror index changes to working directory (download binaries, copy text from index)

**Rationale**: Push files first so the remote is never in a state where metadata references missing content. Pull metadata first so we know what content to fetch. After the git operation, the index is authoritative -- we only need to bring actual files into alignment.

---

## Transport Strategies

The transport strategy is determined by `RemoteType` classification:

```
Device.readRemoteType / isFilesystemType
  ├── RemoteCloud      → Cloud transport (bundle + rclone)
  ├── RemoteDevice     → Filesystem transport (full repo at remote)
  ├── RemoteFilesystem → Filesystem transport (full repo at remote)
  └── RemoteGit        → Git transport (native git push/fetch)
```

### Cloud Transport (Bundle + Rclone)

For cloud remotes, bit uses **dumb storage**:
- Metadata is serialized as a Git bundle and uploaded via rclone
- Files are synced via rclone copy/move/delete operations
- The remote is just a directory of files -- no Git repo, no bit commands work there

**Full layout** (`layout: full`, default): Files at human-readable paths on the cloud AND in CAS.

```
gdrive:Projects/foo/
├── .bit/
│   └── bit.bundle          # Metadata bundle
├── cas/                     # Content-addressed store
│   └── a1/
│       └── a1b2c3d4e5f6...
├── lectures/
│   └── lecture-01.mp3       # Actual files at readable paths
└── data/
    └── dataset.bin
```

**Bare layout** (`layout: bare`): Files only in CAS layout.

```
gdrive:Backup/foo/
├── .bit/
│   └── bit.bundle          # Metadata bundle
└── cas/
    ├── a1/
    │   └── a1b2c3d4e5f6...  # Content blob (keyed by hash)
    └── ...
```

**Push behavior (both layouts):** bit uploads any CAS blobs that exist locally into the remote's CAS layout (`cas/<first-2-chars>/<full-hash>`), then uploads the metadata bundle. For full-layout remotes, bit additionally syncs files to human-readable paths. In lite mode with no local CAS data, only readable copies are uploaded (for full-layout remotes) -- push does not populate local CAS. Progress reporting shows MB/s speed and estimated time remaining.

**Pull behavior (both layouts):** bit fetches the metadata bundle and merges. For full remotes, uses diff-based sync from readable paths. For bare remotes, downloads blobs from `cas/<prefix>/<hash>` and places them at working tree paths.

#### Cloud Bundle Lifecycle

- **On the remote:** The metadata bundle is always stored at **`.bit/bit.bundle`** (single file).
- **Fetch:** (1) Download to staging path `.bit/temp_remote.bundle`. (2) Copy to per-remote path `.bit/index/.git/bundles/<sanitized-name>.bundle` and remove temp. (3) Register as git remote and run `git fetch <name>`. (4) If `git fetch` does not set the ref, use `git bundle list-heads` and manually update the tracking ref.
- **Push:** Create the bundle at `.bit/index/.git/bundles/<name>.bundle` (`git bundle create ... --all`), then upload via rclone to `.bit/bit.bundle`.
- **Per-remote local bundles:** Each remote has its own local bundle file so sequential fetches do not overwrite one another.

### Filesystem Transport (Full Repo)

For filesystem remotes, bit creates a **complete bit repository** at the remote:
- The remote has `.bit/index/.git/` just like a local repo
- Anyone at the remote location can run `bit status`, `bit log`, `bit commit`, etc.
- No bundles needed -- Git talks directly repo-to-repo

**Key insight**: Bundles exist to serialize git history over dumb transports that can only copy files. With filesystem access, git speaks its native protocol.

**Filesystem remote receives pushes via direct path**: The remote side does not need a named git remote pointing back. Different machines can push to the same filesystem remote.

### Text vs Binary File Sync

For filesystem remotes, file sync distinguishes text from binary by examining the metadata file content:

- **Text files**: Content lives in `.bit/index/path`. After git merge/checkout, copy from index to working tree.
- **Binary files**: Content lives in working tree. Copy from source working tree to destination working tree.

### Git Transport (Metadata-Only)

For `RemoteGit` remotes (SSH, HTTPS, bare repos on filesystem), bit uses native `git fetch` and `git push` directly. No rclone, no bundles, no file sync — only metadata (git history) is transferred.

All imported remotes are metadata-only by definition (they come from a git repo with no bit binary data).

#### Dubious Ownership Auto-Fix

When accessing repos on network paths (UNC, USB, NAS), git may report "dubious ownership" because the remote filesystem doesn't record ownership. Bit handles this at two levels:

1. **Proactive**: `ensureSafeDirectory` adds the path to the global `safe.directory` list, unless the list allows it already (`git config --add` itself always appends), before accessing remote index paths (in `setIndexPath`, `filesystemFetch`, `filesystemPushMetadata`, `filesystemFetchHistory`).
2. **Reactive**: `withOwnershipFix` is baked into `runGitWithOutput` and `runGitAt` — if any git command fails with "dubious ownership", it adds the safe.directory entry and retries automatically.

### Filesystem Remote: File Mode and Line Ending Normalization

**File mode:** `filesystemPushMetadata` sets `core.fileMode=false` on the remote's `.bit/index/` before running `git pull --ff-only`. On network filesystems (UNC, USB, NAS), NTFS, and FAT, file permissions are reported differently than what git records. Without this, git treats permission differences as modifications.

**Line ending normalization:** When `.gitattributes` has `eol=lf`, `git pull --ff-only` checks out files with LF line endings. Then `writeMetadataFiles` copies working tree files byte-for-byte (CRLF on Windows) into `.bit/index/`, overwriting the LF files. Git's index stat cache (built from the LF checkout) no longer matches the CRLF files on disk.

`scanAndWrite` runs `git add -u` after `writeMetadataFiles` to fix this. It processes the CRLF files through the clean filter, confirms they produce the same LF blob hash already committed, and updates the stat cache. On local repos this is a no-op (the stat cache already matches from the original `git add`). No history changes; nothing gets staged.

`bit status` faithfully reports git's view of the working tree, including line ending mismatches. If `.gitattributes` specifies `eol=lf` but the working tree has CRLF files, both local and remote `bit status` show the same result.

### The `git push` Antipattern

Do NOT use `git push` to a non-bare repo. Git refuses to update the checked-out branch. The correct approach: Have the remote **fetch** from local, then **merge --ff-only**.

---

## Unified Push Architecture

Push uses a single code path for both cloud and filesystem remotes. The only difference is the metadata transport -- abstracted behind a `PushSeam`:

```
PushSeam:
  ptFetchHistory :: IO (Maybe String)  -- Fetch remote history, return remote hash
  ptPushMetadata :: IO ()              -- Push metadata to remote after file sync
```

Everything else is shared: `classifyRemoteState`, `syncRemoteFiles`, ancestry checks, `--force`/`--force-with-lease`, verification.

**Cloud seam** (`mkCloudSeam`): Downloads/uploads git bundles via rclone. Bundles stored per-remote. For both layouts, file sync uploads blobs present in the local CAS (solid mode) into the remote CAS. For full-layout, additionally syncs readable paths.

**Filesystem seam** (`mkFilesystemSeam`): Uses native git fetch/pull. Metadata pushed via `git pull --ff-only` at the remote side.

**Git seam** (`mkGitSeam`): For `RemoteGit` and non-filesystem metadata-only remotes. Uses native `git fetch`/`git push` directly. No bundles, no rclone. File sync skipped entirely.

**Filesystem metadata-only seam** (`mkFilesystemMetadataSeam`): For filesystem remotes with `layout: metadata`. Detects the remote structure and adapts:
- **Empty/nonexistent**: Initializes a plain git repo (`git init -b main`), then pull-based push
- **Plain git repo** (non-bare): `git pull --ff-only` at the remote root, pulling from local `.bit/index/.git`. Avoids the checked-out-branch problem with `git push`.
- **Bare git repo**: `git push` directly (bare repos accept pushes, no work tree for pull)
- **Bit repo**: `git pull --ff-only` at `<remote>/.bit/index/`, pulling from local `.bit/index/.git`

The detection helper (`detectRemoteGitKind`) runs inside the IO actions at push time. `remote add --metadata-only` allows nonexistent paths — the directory is created on first push.

**Push flow** (all transports):
1. **First-push detection** (filesystem only): Create and initialize remote `.bit/` if needed
2. **Classify remote state** via rclone
3. **Fetch remote history** via seam
4. **Ancestry/force checks**
5. **Derive diff set** -- files changed between remote tracking ref and HEAD
6. **Verify diff set** (proof of possession -- full-layout remotes only; skipped for bare and metadata-only). Only files being synced must match committed metadata; CAS is not consulted (run `bit repair` first if files are corrupted).
7. **Sync files** -- CAS upload; for full remotes, additionally sync readable paths; skipped for metadata-only
8. **Push metadata** via seam
9. **Update tracking ref**

---

## Unified Pull Architecture

Pull mirrors the push design -- a single code path with only the metadata fetch abstracted behind a `PullSeam`:

```
PullSeam:
  psFetchMetadata :: IO Bool           -- Fetch remote metadata, return success
  psVerifyRemote  :: FilePath -> IO ()  -- Verify remote before merge
```

**Cloud seam** (`mkCloudPullSeam`): Downloads bundle via rclone, runs `git fetch <name>`.

**Filesystem seam** (`mkFilesystemPullSeam`): Runs `git fetch <remotePath>/.bit/index` directly.

**Git seam** (`mkGitPullSeam`): Runs `git fetch <name>` using the git remote URL directly. Verification is a no-op.

**Filesystem metadata-only seam** (`mkFilesystemMetadataPullSeam`): For filesystem remotes with `layout: metadata`. Detects the remote structure (plain git, bare git, or bit repo) and fetches from the appropriate git directory. Verification is a no-op (metadata-only remotes have no content to verify). Returns False for empty remotes.

**Pull flow** (all transports):
1. **Fetch remote metadata** via seam
2. **Verify remote** via seam -- full-layout only; skipped for bare, metadata-only, `--accept-remote`, `--manual-merge`
3. **Dispatch by mode**:
   - Normal: Try `git merge --ff-only` first; if histories diverge, fall back to `git merge --no-commit` for three-way merge, then `applyMergeToWorkingDir`
   - `--accept-remote`: Force-checkout (with `--no-track`), then sync files
   - `--manual-merge`: Detect divergence, create conflict directories
4. **Sync files**: Text from index, binary via rclone; for bare remotes, download from CAS; binary sync skipped for metadata-only
5. **Update tracking ref**

---

## Push Force Flags

`--force` and `--force-with-lease` are mutually exclusive.

**`--force`:** Skips the ancestry check. Push proceeds even when remote has diverged or is ahead. For a non-bit-occupied remote, only `--force` allows overwriting.

**`--force-with-lease`:** Proceeds only if nobody else has pushed since our last fetch. Captures the tracking ref before the seam fetch, compares to the post-fetch remote ref. If they differ, error: "Remote has changed since last fetch!"

Neither flag affects verification -- push still verifies the diff set (for full-layout remotes); they only affect ancestry and overwrite policy.

---

## `--metadata-only` Flag (Push and Pull)

`bit push --metadata-only` and `bit pull --metadata-only` override the remote's configured layout to `metadata` for a single operation. This skips binary file syncing without changing the remote's persistent configuration.

Use cases:
- Push only git history to a full remote when binary content hasn't changed
- Pull metadata updates without downloading large binary files (use `bit hydrate` later)
- One-off metadata sync to a remote that normally syncs binaries

The flag is orthogonal to other flags: `bit push -u origin --metadata-only`, `bit pull origin --accept-remote --metadata-only`, etc.
