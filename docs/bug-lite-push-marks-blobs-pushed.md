# Bug: a lite-mode push records blobs as on the remote that were never uploaded

Found 2026-12-22 on bit beefd14 (after the streaming fix), while pushing a lite-mode repository to a filesystem
remote. Written for whoever fixes it.

## What you see

Every push from a lite-mode repository says `Uploading 0 file(s) to CAS`, even when hundreds of new files go to the
remote. The second push onward also says `(N already on remote)`, where N is the number of entries in the
pushed-blobs cache, not what the remote's CAS holds. On the remote the CAS folder is empty.

The files do arrive. With a full-layout remote they're copied to their readable paths afterwards
(`rcloneCopyFiles`, `Bit/Core/Push.hs` around line 527), and that copy prints no line of its own. So the message is
misleading, but the data isn't lost by it.

## The real problem: the pushed-blobs cache is filled with hashes that were never uploaded

`syncRemoteFiles` in `Bit/Core/Push.hs`:

1. `collectCasPaths` (around line 535) returns, for a whole (unchunked) file, its blob only if the blob is in the
   local CAS. In lite mode it never is, so the list is empty. This has been on purpose since 82878ca ("Push no longer
   stages working tree files into local CAS (lite mode stays clean)"). The comments at lines ~500 and ~540 still
   describe the older behaviour from 4f4b80c ("stage it from the working tree"): they're stale.
2. After the upload, around line 517, the cache is refreshed with **every** blob hash of every copied file:

   ```haskell
   pushedHashes <- concat <$> mapM (collectFileBlobHashes indexDir casDir) copyPaths
   writePushedBlobs bitDir (remoteName remote)
       (remoteBlobs `Set.union` Set.fromList pushedHashes)
   ```

   `collectFileBlobHashes` doesn't check whether the blob was uploaded. So after a lite push,
   `.bit/cache/pushed-blobs/<remote>` claims that every file's blob is in the remote CAS, though none is.

The cache's comment says "every blob for the copied files is now on the remote (was already there, or we just
uploaded it)". That holds in solid mode, but not in lite mode.

## Why it matters: losing old versions after switching to solid

Solid mode keeps old versions in the CAS, so the remote's CAS must really hold them. Once a repository has been
pushed in lite mode and then switched to solid (`bit config core.mode solid`), any content whose hash the lite push
recorded is never uploaded to that remote's CAS. bit takes the false cache entry as "already there".

Reproduced with the installed bit, in a scratch folder with a local filesystem remote (full layout):

```sh
bit init; head -c 300000 /dev/urandom > x.bin; bit add x.bin; bit commit -m one
bit remote add full ../full; bit push -u full
#   Uploading 0 file(s) to CAS...      (lite: expected)
cat .bit/cache/pushed-blobs/full       # md5:730c... : claims x.bin's blob is on the remote
ls ../full/cas                         # no such folder: nothing there

bit config core.mode solid
cp x.bin y.bin; head -c 300000 /dev/urandom > z.bin; bit add y.bin z.bin; bit commit -m two
bit push full
#   Uploading 1 file(s) to CAS (1 already on remote)...
# local .bit/cas: 730c... (y.bin = x.bin's content), 7513... (z.bin)
# remote cas/:    7513... only. y.bin's blob was skipped because of the false entry.

head -c 1000 /dev/urandom > y.bin; bit add y.bin; bit commit -m three; bit push full
# remote cas/: 7513..., 1471... (the new y.bin). The old y.bin (730c...) is in no remote CAS.
```

The old `y.bin` can now be restored only from the local CAS. Here the remote's readable `x.bin` happens to hold the
same bytes, but if `x.bin` changes too, that version is gone from the remote. A bare remote (cloud only, CAS only)
would never get the blob at all.

Two other ways to hit it:

- **The same content added again in solid mode.** That is exactly what happened above.
- **A dedup that relies on the cache.** Any later push trusts the cache over the remote.

The pushed-blobs cache test (`test/cli/pushed-blobs-cache.test`) uses solid mode only, so it doesn't catch this.

## The fix

1. **Record only what's really on the remote.** In the cache refresh, keep a hash only if it was already in
   `remoteBlobs` or its blob was in the local CAS (and so uploaded). For example, filter `pushedHashes` with
   `hasBlobInCas casDir` before the union, or build the set from the blobs behind `casRelPaths`. Chunked files are
   fine as they are: their chunks are in the local CAS.
2. **Say what happens.** In lite mode, print no CAS line at all (or "lite mode: no CAS upload"). Print a line for the
   readable-path copy that actually moves the files, e.g. `Copying N file(s) to <remote>...`. Have the "already on
   remote" count mean what it says. For example, count the blobs of this push that were skipped as already there,
   not the size of the cache.
3. **Fix the stale comments** at the two places that still say "stage it from the working tree".
4. **Mend caches already written.** On reading a cache, bit can't tell a good entry from a false one. The simplest
   repair is to drop the cache once after this fix (e.g. a version marker in the cache file; an old or unmarked cache
   is ignored, so the next push queries the remote). Users can also delete `.bit/cache/pushed-blobs/<remote>` by hand.
5. **A test:** in `pushed-blobs-cache.test` (or a new `lite-push-cache.test`): a lite-mode push to a filesystem
   remote, then check that `.bit/cache/pushed-blobs/<remote>` doesn't list the file's hash. Then switch to solid,
   add a copy of the same file, push, and check the remote `cas/` holds its blob.

## Where we stand (song-studio)

`~/song-studio-ml/originals` is a lite repository pushed to the USB drive (full layout). Its files are all on the
drive at their readable paths, and `bit --remote usb verify` confirmed them. Its `.bit/cache/pushed-blobs/usb`
holds 715 false entries. This is harmless while the repository stays lite. Delete that file before ever switching
it to solid.
