# Bug: `bit add <child>` of a bit subrepo strands the child's history

Found 2026-12-24 on bit 2478f44 (Linux), while making a parent bit repo for three existing bit repos. Written for
whoever fixes it.

## Reproduce

```bash
mkdir -p parent/child && cd parent/child
echo hello > a.txt && head -c 2000000 /dev/urandom > big.bin
bit init && bit add . && bit commit -m first
cd .. && bit init
bit add child                 # git prints the "embedded repository" hint
bit commit -m "child as a subrepo"   # creates: mode 160000 child/.bit/index
cd child && bit log           # fatal: not a git repository ... bit: git exited with code 128
```

## What happens

- Flow 1 step 2 (`docs/spec/submodule-support.md`) moves `child/.bit/index/.git/` to
  `parent/.bit/index/child/.bit/index/.git/`.
- Step 3 assumes `git add` then moves that `.git/` into `.bit/index/.git/modules/...` and leaves a gitlink file.
  **Plain `git add` does not do that**: it only records the 160000 entry and prints the embedded-repo hint. Only
  `git submodule add` or `git submodule absorbgitdirs` moves a git directory into `modules/`.
- So no `modules/` folder exists, no gitlink file is written, and step 4 has nothing to copy back:
  `child/.bit/index/` holds the metadata files but no `.git`, and the child repo stops working. Its history is
  still whole, at `parent/.bit/index/child/.bit/index/.git/`.
- There's also no `.gitmodules` entry, so a clone of the parent couldn't bring the child back.

The git-subrepo path (Flow 1, `a/sub/.git/` a directory) makes the same assumption and probably has the same problem.

## A likely fix

After step 3, run `git -C .bit/index submodule absorbgitdirs <path>` (or register it with
`git -C .bit/index submodule add ./<path> <path>`, which writes `.gitmodules` too). Then write the rewritten
gitlink to the working directory as step 4 describes. Add a test where the child keeps working after `bit add`,
`bit commit` in the parent, and a further commit in the child.

## Recover a stranded child (by hand)

`mv parent/.bit/index/child/.bit/index/.git parent/child/.bit/index/.git`, then `git -C parent/.bit/index rm --cached
child/.bit/index` and commit.
