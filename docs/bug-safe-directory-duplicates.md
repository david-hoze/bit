# Bug: every bit command adds duplicate `safe.directory` lines to the user's ~/.gitconfig

Found 2026-12-27 with the installed bit on Linux; the code quoted is from main at 10e1498. Written for whoever fixes it.

## What you see

`~/.gitconfig` keeps growing. On one computer it held 968 `safe.directory` lines for 69 different folders (one folder 86
times), on another 211 for 10. Every command adds to it, also those that only read, such as `bit status` and `bit log`.

## Reproduce

With a separate git configuration, so your own isn't touched:

```sh
D=$(mktemp -d); export HOME=$D GIT_CONFIG_GLOBAL=$D/.gitconfig; touch $GIT_CONFIG_GLOBAL
mkdir $D/r; cd $D/r; bit init
git config --global --get-all safe.directory | wc -l     # 1
for i in 1 2 3 4 5; do bit status; done
git config --global --get-all safe.directory | wc -l     # 11, all the same path
```

Measured: 1 after `init`, then 2 more for each of `status`, `add`, `commit`, `log`, `remote add`, `push` and `pull`.

## Cause

`ensureSafeDirectory` in `Bit/Git/Run.hs` (line 468) always runs:

```haskell
void $ spawnGit ["config", "--global", "--add", "safe.directory", safePath]
```

Its comment says "Silently succeeds if the path is already listed (git deduplicates)", and the one on `setIndexPath` (line
114) says "git ignores duplicate safe.directory entries". Both are wrong: `git config --add` always appends a line, whether
or not the same value is there. `setIndexPath` calls it, and that runs on every command. The count of 2 per command suggests
that it's reached twice per command; I haven't traced where the second call comes from.

The same `--add` without a check is in:

- `Bit/Core/Init.hs`, line 199 (fresh init)
- `Bit/Core/Import.hs`, line 69
- `fixDubiousOwnership` in `Bit/Git/Run.hs`, line 488 (only after git has refused the folder)

`ensureSafeDirectory` is also called from `Bit/Core/Push.hs` (159, 176, 248, 266), `Pull.hs` (169) and `Fetch.hs` (73).

## Why it matters

- The file grows without end, and git reads all of it on every call.
- Read-only commands rewrite the user's global git configuration.
- Commands running at the same time compete for `~/.gitconfig.lock`. Eight `bit status` at once added 12 lines instead of 16,
  so some of the writes most likely failed on the lock. The exit code is thrown away (`void`), so nothing is said. The
  user's own `git config --global` could fail in the same way at that moment.

## Suggested fix

In `ensureSafeDirectory`, read the list first (`git config --global --get-all safe.directory`; exit code 1 means there are no
entries) and add the path only if no line equals it exactly. Use the function in `Init.hs` and `Import.hs` too, instead of
their own `--add`, and correct the two comments.

Things to watch:

- Compare the path in the form it's written in (forward slashes, as `safePath`).
- An entry `*` allows every folder, so nothing needs adding then. An empty entry clears the ones before it: only entries
  after the last empty one count.
- The check costs one more git process per command, in place of the write. Remembering in the process which paths were
  already checked saves the second one.
- Two commands at once can still both see "not listed" and both add. That's harmless: it can't keep growing.

Existing duplicates: bit could leave them, or remove only exact repeats of its own paths. Don't clean the user's file
without saying so. `git config --global --unset-all safe.directory <pattern>` takes a regular expression, so a path needs
escaping.

## Tests to add

- `init`, then `status` several times: exactly one line for the repository.
- `push`, `fetch` and `pull` with a filesystem remote, twice: no path is listed more than once.
- A `safe.directory` line the user already had stays as it was.

Set `GIT_CONFIG_GLOBAL` to a file of the test's own, so that the suite doesn't write to the real one. It does now: 44 of
the lines above are for `test/cli/output/work_proto_b`.
