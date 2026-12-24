## Submodule Support

bit supports two kinds of submodules: **git subrepos** (directories with a `.git/` directory) and **bit subrepos** (directories with a `.bit/` directory). Submodule operations are organized into two flows based on direction:

- **WorkingDir → Index** (`bit add <path>`): The user has a local subrepo. Put a gitlink to the child's git directory in the parent's `.bit/index/` and let git create the `160000` entry. The child itself is not touched.
- **`bit submodule` commands**: Run `git submodule` on the parent's index repo with the user's directory as the work tree. Git puts the children where the user works on them.

### Background: How Git Stores Submodules

Git represents a submodule as a tree entry with mode `160000` (a "gitlink") pointing to a commit hash. The submodule's actual `.git` data lives under the parent repo's `.git/modules/<path>/`, and the submodule's working tree has a `.git` file (not directory) containing a `gitdir:` pointer back to it:

```
extern/lib/.git  →  "gitdir: ../../.git/modules/extern/lib"
```

When `git add extern/lib` is run, git detects the `.git` presence inside `extern/lib/`, recognizes it as a nested repo, and creates the `160000` entry. `git submodule add` automates the process of cloning, wiring up the modules directory, creating the gitlink, and registering in `.gitmodules`.

### Two Flows

Submodule operations fall into two directions. Each direction has its own mechanism; they do not share code paths.

#### Flow 1: Working Directory → Index (`bit add <path>`)

The user has a local subrepo in the working directory and wants to register it with the parent. The working directory already has the correct content — the index needs to catch up.

**Git subrepo** (`a/sub/.git` exists, as a directory or a gitlink file):

1. **Detect**: `a/sub/.git` resolves to a git directory
2. **Link**: write `.bit/index/a/sub/.git`, a gitlink file with the relative path to that directory (`gitdir: ../../../../a/sub/.git`)
3. **Git add**: `git -C .bit/index add a/sub` -- git follows the gitlink, detects the nested repo and creates the `160000` entry

**Bit subrepo** (`a/sub/.bit/` exists): the same, for the path `a/sub/.bit/index`, where the child keeps its git directory.

**The child's git directory is never moved.** The child keeps working as an independent repo, and the parent reads its current commit through the gitlink, so `bit status` in the parent shows new child commits and `bit add a/sub` records them. This is also what plain `git add` does with an embedded repo.

Moving it under the parent's `.git/modules/` (`git submodule absorbgitdirs`) does not work here: git sets `core.worktree` to the index copy, so the child would report all its real files as deleted.

The index copy of the child contains only the gitlink, so git would always call the child modified. `bit add` sets `diff.ignoreSubmodules = dirty` in the parent's index repo so that only new commits count.

bit up to v0.1.3 did move the directory, to `.bit/index/a/sub/.git/` or `.bit/index/a/sub/.bit/index/.git/`, which left the child without a repo. `bit add a/sub` in the parent detects this and moves it back.

`bit add` does not write a `.gitmodules` entry, since it does not know where the child can be cloned from. A clone of the parent records which child commit belongs to it but cannot fetch the child; push the child to its own remote. Use `bit submodule add <url> <path>` for a child that clones should fetch.

Note: for bit subrepos, the path of the `160000` entry is `a/sub/.bit/index`, not `a/sub/`. The child's working directory files (`a/sub/*.mp4` etc.), CAS (`a/sub/.bit/cas/`), and config (`a/sub/.bit/config`) are untouched — they remain in the working directory. Only the child's git metadata is tracked by the parent.

#### Flow 2: `bit submodule` commands

Every subcommand runs as:

```
git --git-dir=.bit/index/.git --work-tree=<repo root> submodule <args>
```

Git clones into the user's `<path>/`, keeps the child's git directory in `.bit/index/.git/modules/<path>/`, writes the child's gitlink and sets its `core.worktree` to the user's `<path>/`. So the child is an ordinary git submodule: `git status` and `git commit` inside it see the user's files, `foreach` runs there, and `deinit` refuses to discard local changes unless forced. bit copies and deletes no child files itself. Paths are relative to the directory the command is run in.

Afterwards bit updates the index:

1. Copy `.gitmodules` to `.bit/index/`
2. For each child listed in it, write the gitlink `.bit/index/<path>/.git`, as in Flow 1

Before running git, bit repairs what bit up to v0.1.4 left behind. Those versions cloned into `.bit/index/<path>/` and copied the files out:

- `.gitmodules` was never written to the working directory, so the next scan deleted it. It is restored if git still tracks it.
- The child's `core.worktree` pointed at the index copy, so the child reported the user's files as deleted. It is pointed at the user's directory. No files are changed.

Any subcommand does this, including `bit submodule status`.

In junction mode git runs in `.bit/index/` directly and none of this applies.

### Scanner Behavior

The scanner **entirely ignores** git and bit subrepos. When the scanner encounters a directory containing `.git/` (a git subrepo) or `.bit/` (a bit subrepo), it does not descend into it and does not copy any files. These directories are opaque boundaries.

This means:

- Flow 1 (`bit add` of a local subrepo) is not a scanner operation. It is handled by the `bit add` command directly: write the gitlink, run `git add`.
- Flow 2 (`bit submodule` commands) is handled by git. The scanner is not involved, except that it treats `.gitmodules` as an ordinary file.
- For ongoing work, the user operates inside the subrepo independently (using `bit` or `git` commands within the child). The parent only sees the `160000` commit pointer, updated when the user runs `bit add <path>` or `bit add <path>/.bit/index` from the parent.

### Verify, Push and Pull

A `160000` entry is a pointer to a commit in another repo, not a file. Verify, repair, push and pull skip these entries when listing files (`Git.parseLsTreeFiles`, `--ignore-submodules=all`). The entry itself travels with the parent's metadata.

### Day-to-Day Workflow

**Working inside a submodule** (git subrepo):

```
cd a/sub/
# This is an independent git repo with its own .git/
# edit files, git add, git commit — works normally within the child
```

**Working inside a submodule** (bit subrepo):

```
cd a/sub/
# This is an independent bit repo with its own .bit/
# bit add, bit commit — works normally within the child
# Large files managed by child's own CAS and remotes
```

**Updating the parent after child commits:**

```
cd /repo-root/
bit add a/sub          # updates 160000 pointer (git or bit subrepo)
bit commit -m "bump submodule"
```

**Cloning a parent with submodules:**

```
bit clone <url> project
cd project/
bit submodule update --init
# git clones each child into <path>/
# For bit subrepos: user runs bit init or bit clone inside <path>/ to
# set up the child's .bit/ structure, CAS, and remotes
```

### What Bit Does NOT Do

- **No submodule handling in the scanner**: The scanner does not descend into directories that contain `.git/` or `.bit/`. It does not parse `.gitmodules`, check for `160000` entries, or copy submodule content. Subrepo directories are opaque boundaries.
    
- **No automatic child `bit init`**: When cloning a parent that contains bit subrepo submodules, the user must explicitly initialize the child's `.bit/` structure. The parent only tracks the child's git metadata (`.bit/index/`), not the child's CAS, config, or remotes.
    
- **No `EntryKind` change**: Submodule directories do not need a new `Submodule` variant in `EntryKind`. The gitlink file is a small text file handled by git, not by the scanner's classification logic.
    
- **No CAS nesting**: The parent's CAS does not store the child's large files. Each bit repo manages its own CAS and remotes independently.
    

### Summary

| Operation                        | Flow               | What happens                                                                    |
| -------------------------------- | ------------------ | ------------------------------------------------------------------------------- |
| `bit add <path>` (git subrepo)   | WorkingDir → Index | Link index → child's `.git/`, `git add`                                         |
| `bit add <path>` (bit subrepo)   | WorkingDir → Index | Link index → child's `.bit/index/.git/`, `git add`                              |
| `bit submodule <args>`           | `bit submodule`    | `git submodule` with the repo root as work tree, then link the index            |
| Scanner                          | —                  | Ignores subrepo directories entirely (opaque boundary)                          |