# Feature request: answer verify's questions without a terminal

Written 2026-12-22 (bit beefd14), from running bit in scripts and from an AI agent, where there is no terminal.

## The problem

`bit verify` and `bit --remote <name> verify` stop to ask twice, and only a terminal can answer:

1. **"Continue full hashing? [y/N]"**: `Bit/Scan/Local.hs` around line 612. bit asks when hashing looks like it will
   take over a minute (it measures the speed on one file). If stdin isn't a terminal, it takes the answer as no
   (`pure True -- non-interactive: skip`) and checks only the sizes.
2. **"N issues found. Repair? [y/N]"**: `Bit/Core/Verify.hs` around line 231 (`repairFlow`, `PromptRepair`). If stdin
   isn't a terminal, it skips the repair.

So a script or a scheduled job can't ask for a full check. `echo y | bit verify` doesn't work either, because a pipe
isn't a terminal. What works today is a made-up terminal:

```sh
(sleep 90; echo y; sleep 1500) | script -qec 'bit --remote usb verify' /dev/null
```

That depends on timing: the answer has to arrive after the question.

It's also easy to miss. In a script, the question is printed, the size-only check runs, and bit exits 0, so the
caller can believe the files were hashed when they weren't.

On a slow USB drive (17 MB/s) this comes up every time: a full check of 10 GB takes about 10 minutes, well over the
one-minute threshold.

## What's wanted

1. **Flags that answer in advance**, valid wherever bit asks:
   - `bit verify --full`: always hash every file, no question. Also for `--remote`.
   - `bit verify --size-only` (or `--quick`): sizes only, no question, the current non-interactive behaviour made
     explicit.
   - `bit verify --repair` / `--no-repair`: answer the repair question. (`bit repair` exists, but a scheduled
     "check, and fix what's wrong" is one command this way.)
   - Perhaps one general `--yes` / `-y` for every question, as many tools have. The specific flags above are clearer
     about what "yes" means, so they come first.
2. **A setting for the default**, for a repository or a remote that's always slow or always checked in full:
   e.g. `bit config verify.hash full|size|ask` (default `ask`, as today).
3. **Say what was done.** When bit answers for itself (no terminal, no flag), it should print one plain line at the
   end: e.g. `Checked sizes only (no terminal to ask); run 'bit verify --full' to hash.` A size-only result is
   weaker evidence, so it should never look the same as a full check.
4. **Optionally, an exit code** that tells a full check from a size-only one, so a script can tell them apart.
   For example, 0 for all hashed and matching, and a distinct non-zero code (documented) for "sizes only". This
   needs care not to break existing callers, so maybe only with `--full`, which would fail if hashing couldn't run.

## Tests

In `test/cli/` (the tests run without a terminal, which is exactly the case):

- A repository with a file over 20 MB on a slow path (or a way to force the threshold low, e.g. an environment
  variable for the minute limit, which also helps testing). `bit verify --full` hashes it with no question and
  catches a file whose bytes were changed while its size stayed the same. `bit verify` without a flag reports that
  it checked sizes only.
- `bit --remote <fs-remote> verify --full` does the same on a remote.
- A deliberately broken file: `bit verify --repair` repairs it without a question, `--no-repair` exits non-zero
  without repairing.
