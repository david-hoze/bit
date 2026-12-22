# Bug: `bit push` reads every file whole into memory (crashes on files bigger than free RAM)

Found 2026-12-22 by a Claude session working on another project (song-studio), on bit v0.1.1 (commit f964426, the
same as `main` then). This document is for the session that fixes it.

## What happened

On a Linux machine with 3.2 GB of RAM, `bit push -u usb` of a lite-mode repository to a filesystem remote (a folder
on a USB drive) used up all memory and the machine's session crashed. The repository was 9 GB; its biggest file is a
2.1 GB zip. Two other repositories (largest files about 56 MB and 120 MB) pushed fine on the same machine, so it is
the size of the biggest file that matters, not the size of the repository. Nothing reached the remote except
`.bit/` metadata.

## The cause

`Bit/Scan/Verify.hs`, `verifyFiles` (the "proof of possession" check that `Bit/Core/Push.hs`'s `syncRemoteFiles`
runs on every file it is about to copy, the "Verifying N file(s) to sync..." line):

```haskell
-- Bit/Scan/Verify.hs, verifyFiles / verifyOneFile, line 360-361 at f964426
actualHash <- hashFileLike (metaHash mc) workPath
actualSize <- fromIntegral . BS.length <$> BS.readFile workPath
```

The hash is computed in constant memory (`Bit/Config/Metadata.hs`, `streamDigest`, 64 KB chunks), but the size is
taken by reading the entire file into a strict `ByteString` and measuring its length. A 2.1 GB file needs 2.1 GB of
heap at once. On a first push to an empty remote every file is in the copy list, so the biggest file in the repository
decides whether the push survives.

## The same pattern elsewhere (same fix or a streaming one)

Size only, so `getFileSize` is enough:

- `Bit/Scan/Verify.hs` line 303: the `(BinaryEntry _ eh es, TextEntry _)` case of the mismatch report.
- `Bit/Scan/Verify.hs` line 317: `reportTextMismatch`.

Whole file read to copy or store it (only on solid-mode / CAS paths; these need streaming, not just a size call):

- `Bit/CAS.hs` line 43, `writeBlobToCas`: `BS.readFile sourcePath` then `atomicWriteFile`. Should copy in chunks (or
  `copyFile` into a temp file in the same directory, then rename, to keep the atomic write).
- `Bit/CAS.hs` line 59, `copyBlobFromCasTo`: the same, for restoring.
- `Bit/CDC/Store.hs` line 27, `writeChunkedBlobToCas`: reads the whole source to cut chunks out of it. Should read
  each chunk's byte range from a handle (`hSeek` + `BS.hGet`) instead.
- `Bit/CDC/Reassemble.hs` lines 35 and 45: reads chunks (small, fine) and then the whole reassembled file again to
  check its hash; the check should use `hashFile` (streaming) on the path.
- `Bit/Scan/Verify.hs` line 444: copies the fetched remote bundle by reading it whole (`BS.readFile localDest >>=
  BS.writeFile fetchedPath`); bundles are metadata and usually small, but `copyFile` is simpler and safe.

Not a problem (small metadata files): the `BS.readFile` calls on `.bit` files, metadata files, manifests and configs
(`Commands.hs`, `Core/Helpers.hs` `readFileMaybe`, `Rclone/Sync.hs` `isTextMetadataFile`, `Device/Identity.hs`,
`Scan/Local.hs`).

## The fix (the part that broke the push)

In `Bit/Scan/Verify.hs`, take the size from the file system. `System.Directory` is already imported there; add
`getFileSize` to its import list:

```haskell
import System.Directory (doesFileExist, ..., getFileSize)

-- line 361
actualSize <- getFileSize workPath

-- lines 303 and 317
actualSize <- getFileSize fsPath
```

No conversion is needed: `metaSize` (`Bit/Config/Metadata.hs`) and the size fields of `HashMismatch` are `Integer`,
as `getFileSize` returns. If `BS` is then unused in `Verify.hs`, drop the import (the build uses `-Wall`). On Windows, if `fsPath` can be a UNC path (see the comments in `Rclone/Sync.hs` about GHC's `\\?\`
prefix), use whatever `Bit.Platform` wrapper the code base uses for that case.

Then the CAS / CDC places above, with streaming copies, so that switching a repository to solid mode doesn't bring
the same crash back.

## How to test it

bit is built with `-rtsopts`, so the heap can be capped from the command line:

```bash
# a repo with one file bigger than the cap, pushed to a filesystem remote
mkdir -p /tmp/bigtest/repo /tmp/bigtest/remote && cd /tmp/bigtest/repo
bit init && head -c 300M /dev/urandom > big.bin && bit add big.bin && bit commit -m big
bit remote add fs /tmp/bigtest/remote
bit push -u fs +RTS -M64m -RTS      # before the fix: heap overflow; after: Push complete.
```

Worth adding as a shelltest in `test/cli/` (smaller file, e.g. 50 MB against `-M16m`, to keep CI quick), and the same
for `bit verify` with a changed big file (the mismatch report path), and for solid mode (`bit config core.mode solid`,
`bit add`, `bit push`, `bit restore`) once the CAS paths stream.

Follow the repository's own `CLAUDE.md` for building (cabal only) and for how CLI tests are written and run.

## Where it was found

The machine that crashed keeps a 9 GB repository (`~/song-studio-ml/originals/`) that still needs pushing to its USB
remote; after the fix, install the new bit there and run `bit push -u usb` in that folder to confirm.
