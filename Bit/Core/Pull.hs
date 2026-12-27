{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Bit.Core.Pull
    ( pull
    , pullAcceptRemoteImpl
    , pullManualMergeImpl
    , pullWithCleanup
    , pullNormalImpl
    , DivergentFile(..)
    , findDivergentFiles
    , createConflictDirectories
    , printConflictList
    ) where

import Prelude hiding (log)
import System.FilePath ((</>), normalise)
import Control.Monad (when, unless, void, forM_)
import Data.Foldable (traverse_)
import System.Exit (ExitCode(..), exitWith)
import qualified Bit.Git.Run as Git
import qualified Bit.Rclone.Run as Transport
import qualified Bit.Scan.Verify as Verify
import qualified Bit.Core.Conflict as Conflict
import qualified Bit.Scan.Remote as Remote.Scan
import qualified Data.List as List
import qualified Data.Map as Map
import System.IO (stderr, hPutStrLn)
import Control.Exception (try, SomeException, throwIO)
import Bit.Utils (toPosix, filterOutBitPaths, shortRefDisplay)
import Data.Maybe (maybeToList)
import Bit.Remote (Remote, remoteName, remoteUrl, remoteSsh, remoteAddress, RemotePath(..))
import Bit.Types (BitM, BitEnv(..), Hash, HashAlgo(..), FileEntry(..), EntryKind(..), syncHash, runBitM, unPath)
import Control.Monad.Trans.Reader (asks)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Bit.Config.Metadata (MetaContent(..), serializeMetadata, displayHash, validateMetadataDir)
import Bit.IO.Concurrency (Concurrency(..))
import Bit.Core.Helpers
    ( PullMode(..)
    , PullOptions(..)
    , isFilesystemRemote
    , withRemote
    , getLocalHeadE
    , gitQuery
    , gitRaw
    , tell
    , tellErr
    , fileExistsE
    , createDirE
    , copyFileE
    , writeFileAtomicE
    , printVerifyIssue
    , formatVerifiedRemoteFiles
    , checkFilesystemRemoteIsRepo
    )
import Bit.Rclone.Sync
    ( syncAllFilesFromHEAD
    , applyMergeToWorkingDir
    )
import Bit.Core.Fetch (fetchSshHistory, fetchRemoteBundle, saveFetchedBundle, FetchOutcome(..), printFetchBanner)
import qualified Bit.Device.Identity as Device
import Bit.Core.Push (RemoteGitKind(..), detectRemoteGitKind)
import qualified Bit.Core.Ssh as Ssh
import Bit.Ssh.Protocol (VerifyDepth(..))
import Bit.Ssh.Target (SshTarget)

-- ============================================================================
-- PullSeam: abstracts fetch/verify differences between cloud and filesystem
-- ============================================================================

-- | Seam that abstracts the transport-specific parts of pull.
-- Mirrors 'PushSeam' in Push.hs.
data PullSeam = PullSeam
    { psFetchMetadata :: IO Bool           -- ^ Fetch remote metadata; return True on success
    , psVerifyRemote  :: FilePath -> IO ()  -- ^ Verify remote files; exits on failure
    }

-- | Cloud pull seam: fetches bundle, verifies via remote hash comparison.
mkCloudPullSeam :: Remote -> PullSeam
mkCloudPullSeam remote = PullSeam
    { psFetchMetadata = do
        maybeBundlePath <- fetchRemoteBundle remote
        case maybeBundlePath of
            Nothing -> pure False
            Just bPath -> do
                outcome <- saveFetchedBundle remote (Just bPath)
                case outcome of
                    FetchError err -> hPutStrLn stderr $ "Error: " ++ err
                    _ -> pure ()
                (_, countOut, _) <- Git.runGitWithOutput ["rev-list", "--count", Git.remoteTrackingRef name]
                let n = takeWhile (`elem` ['0'..'9']) (filter (/= '\n') countOut)
                putStrLn $ "remote: Counting objects: " ++ (if null n then "0" else n) ++ ", done."
                pure True
    , psVerifyRemote = \cwd -> do
        putStrLn "Verifying remote files..."
        result <- Verify.verifyRemote cwd remote Nothing (Parallel 0)
        if null result.vrIssues
            then putStrLn $ formatVerifiedRemoteFiles result.vrCount
            else do
                hPutStrLn stderr $ "error: Remote files do not match remote metadata (" ++ show (length result.vrIssues) ++ " issues)."
                mapM_ (printVerifyIssue id) result.vrIssues
                dieRemoteVerifyFailed "hint: Run 'bit --remote <name> verify' to see all mismatches."
    }
  where name = remoteName remote

-- | Git-native pull seam for metadata-only remotes (GitHub, GitLab, bare repos).
-- Fetches via git, no remote verification needed (no content to verify).
mkGitPullSeam :: Remote -> PullSeam
mkGitPullSeam remote = PullSeam
    { psFetchMetadata = do
        let name = remoteName remote
        (fetchCode, _, fetchErr) <- Git.runGitWithOutput ["fetch", name]
        when (fetchCode /= ExitSuccess) $
            hPutStrLn stderr $ "Error fetching from remote: " ++ fetchErr
        printFetchBanner name (name ++ "/main")
        pure (fetchCode == ExitSuccess)
    , psVerifyRemote = \_ -> pure ()  -- No content to verify
    }

-- | Filesystem pull seam: git-fetches from local .bit/index, verifies locally.
mkFilesystemPullSeam :: Remote -> PullSeam
mkFilesystemPullSeam remote = PullSeam
    { psFetchMetadata = do
        putStrLn $ "Pulling from filesystem remote: " ++ remotePath
        checkFilesystemRemoteIsRepo (RemotePath remotePath)
        void $ Git.addRemote name (remotePath </> ".bit" </> "index")
        putStrLn "Fetching remote commits..."
        (fetchCode, _fetchOut, fetchErr) <- Git.runGitWithOutput ["fetch", name]
        when (fetchCode /= ExitSuccess) $ do
            hPutStrLn stderr $ "Error fetching from remote: " ++ fetchErr
            exitWith fetchCode
        printFetchBanner name (name ++ "/main")
        pure True
    , psVerifyRemote = \_ -> do
        putStrLn "Verifying remote repository..."
        result <- Verify.verifyLocalAt remotePath Nothing (Parallel 0)
        if null result.vrIssues
            then putStrLn $ formatVerifiedRemoteFiles result.vrCount
            else do
                hPutStrLn stderr $ "error: Remote working tree does not match remote metadata (" ++ show (length result.vrIssues) ++ " issues)."
                mapM_ (printVerifyIssue id) result.vrIssues
                dieRemoteVerifyFailed "hint: Run 'bit verify' in the remote repo to see all mismatches."
    }
  where
    name = remoteName remote
    remotePath = remoteUrl remote

-- | SSH pull seam: fetches with git, and has bit on the other computer compare
-- its files with its last commit.
mkSshPullSeam :: Remote -> SshTarget -> PullSeam
mkSshPullSeam remote target = PullSeam
    { psFetchMetadata = do
        putStrLn $ "Pulling from SSH remote: " ++ remoteAddress remote
        fetchSshHistory remote target
        mHash <- Git.getRemoteTrackingHash name
        case mHash of
            Nothing -> do
                hPutStrLn stderr "error: The remote has no commits yet. Nothing to pull."
                exitWith (ExitFailure 1)
            Just _ -> do
                printFetchBanner name (name ++ "/main")
                pure True
    , psVerifyRemote = \_ -> do
        putStrLn "Verifying remote repository..."
        (result, _) <- Ssh.sshVerify remote target VerifyCached
        if null result.vrIssues
            then putStrLn $ formatVerifiedRemoteFiles result.vrCount
            else do
                hPutStrLn stderr $ "error: Remote working tree does not match remote metadata (" ++ show (length result.vrIssues) ++ " issues)."
                mapM_ (printVerifyIssue id) result.vrIssues
                dieRemoteVerifyFailed "hint: Run 'bit verify' in the remote repo to see all mismatches."
    }
  where name = remoteName remote

-- | Filesystem metadata-only pull seam.
-- Detects what's at the remote path (plain git repo or bit repo) and fetches
-- from the appropriate git directory.  No content to verify (metadata-only).
mkFilesystemMetadataPullSeam :: Remote -> PullSeam
mkFilesystemMetadataPullSeam remote = PullSeam
    { psFetchMetadata = do
        let name = remoteName remote
            remotePath = remoteUrl remote
        kind <- detectRemoteGitKind remotePath
        case kind of
            RemoteIsEmpty -> do
                hPutStrLn stderr "error: Remote is empty. Nothing to pull."
                pure False
            _ -> do
                let target = case kind of
                        RemoteIsBitRepo -> remotePath </> ".bit" </> "index"
                        _               -> remotePath
                putStrLn $ "Pulling from filesystem remote: " ++ remotePath
                Git.ensureSafeDirectory target
                void $ Git.addRemote name target
                putStrLn "Fetching remote commits..."
                (fetchCode, _, fetchErr) <- Git.runGitWithOutput ["fetch", name]
                when (fetchCode /= ExitSuccess) $ do
                    hPutStrLn stderr $ "Error fetching from remote: " ++ fetchErr
                    exitWith fetchCode
                printFetchBanner name (name ++ "/main")
                pure True
    , psVerifyRemote = \_ -> pure ()  -- No content to verify (metadata-only)
    }

-- ============================================================================
-- Pull operations
-- ============================================================================

hintPullAcceptRemote :: String
hintPullAcceptRemote = "hint: Run 'bit pull --accept-remote' to accept the remote's actual state."

-- | Print verify hint, pull-accept-remote hint, and exit with failure.
dieRemoteVerifyFailed :: String -> IO ()
dieRemoteVerifyFailed hintVerify = do
    hPutStrLn stderr hintVerify
    hPutStrLn stderr hintPullAcceptRemote
    exitWith (ExitFailure 1)

-- | Unified pull entry point. Builds the appropriate seam for cloud vs
-- filesystem, runs fetch + verify, then dispatches to the mode handler.
pull :: PullOptions -> BitM ()
pull opts = withRemote $ \remote -> do
    cwd <- asks envCwd
    isFs <- isFilesystemRemote remote
    mType <- liftIO $ Device.readRemoteType cwd (remoteName remote)
    rawLayout <- liftIO $ Device.readRemoteLayout cwd (remoteName remote)
    -- Seam selection uses real layout; sync decisions use effective layout
    let layout = if pullMetadataOnly opts then Device.LayoutMetadata else rawLayout
    let seam = case (mType, rawLayout) of
            _ | Just target <- remoteSsh remote -> mkSshPullSeam remote target
            (Just Device.RemoteGit, _)       -> mkGitPullSeam remote
            (_, Device.LayoutMetadata)        -> case mType of
                Just Device.RemoteCloud       -> mkCloudPullSeam remote
                _ | isFs                      -> mkFilesystemMetadataPullSeam remote
                _                             -> mkGitPullSeam remote
            _ | isFs                          -> mkFilesystemPullSeam remote
            _                                 -> mkCloudPullSeam remote

    fetchOk <- liftIO $ psFetchMetadata seam
    when fetchOk $ do
        -- Skip verify for bare/metadata-only remotes (no readable tree to verify).
        unless (pullMode opts `elem` [PullAcceptRemote, PullManualMerge]) $
            when (layout == Device.LayoutFull || (isFs && layout /= Device.LayoutMetadata)) $
                liftIO $ psVerifyRemote seam cwd

        case pullMode opts of
            PullAcceptRemote -> pullAcceptRemoteImpl remote layout
            PullManualMerge  -> pullManualMergeImpl remote
            PullNormal       -> pullWithCleanup remote layout

-- | Pull with --accept-remote: force-checkout the remote branch, then sync files.
-- Fetch is already done by the seam; this only does checkout + sync.
pullAcceptRemoteImpl :: Remote -> Device.RemoteLayout -> BitM ()
pullAcceptRemoteImpl remote layout = do
    cwd <- asks envCwd
    isFs <- isFilesystemRemote remote
    let name = remoteName remote
        remoteRoot = remoteUrl remote
        mRemote = if isFs then Nothing else Just remote
    lift $ tell "Accepting remote file state as truth..."

    -- Record current HEAD before checkout (for diff-based sync)
    oldHead <- lift getLocalHeadE

    -- Force-checkout the remote branch
    checkoutCode <- lift $ Git.checkoutRemoteAsMain name
    case checkoutCode of
        ExitSuccess -> do
            -- Sync text files from index to working tree (all layouts).
            -- Binary sync handled inside sync functions (skipped for metadata-only).
            maybe (lift $ syncAllFilesFromHEAD remoteRoot cwd layout mRemote)
                  (\oh -> lift $ applyMergeToWorkingDir remoteRoot cwd oh layout mRemote) oldHead

            -- Update tracking ref
            maybeRemoteHash <- lift $ Git.getRemoteTrackingHash name
            lift $ traverse_ (void . Git.updateRemoteTrackingBranchToHash name) maybeRemoteHash

            lift $ tell "Pull with --accept-remote completed."
        _ -> lift $ tellErr "Error: Failed to checkout remote state."

-- | Pull with --manual-merge: detect remote divergence and create conflict directories.
-- Fetch is already done by the seam; this reads the tracking ref directly.
pullManualMergeImpl :: Remote -> BitM ()
pullManualMergeImpl remote = do
    cwd <- asks envCwd
    isFs <- isFilesystemRemote remote
    let name = remoteName remote

    -- Tracking ref already set by seam (cloud: saveFetchedBundle, filesystem: git fetch)
    maybeRemoteHash <- lift $ Git.getRemoteTrackingHash name
    case maybeRemoteHash of
        Nothing -> lift $ tellErr "Error: Could not read remote tracking ref."
        Just remoteHash -> do
            entries <- liftIO $ Verify.loadMetadata (Verify.FromCommit remoteHash) Sequential
            let remoteMeta = Verify.binaryEntries entries
            lift $ tell "Scanning remote files... done."
            result <- lift $ Remote.Scan.fetchRemoteFiles remote
            case result of
                Left _ -> lift $ tellErr "Error: Could not fetch remote file list."
                Right remoteFiles -> do
                    let filteredRemoteFiles = filterOutBitPaths remoteFiles
                    bitDir <- asks envBitDir
                    localMeta <- lift $ Verify.loadBinaryMetadata (bitDir </> "index") (Parallel 0)

                    let remoteFileMap = Map.fromList
                          [ (normalise (unPath e.path), (h, e.kind))
                          | e <- filteredRemoteFiles
                          , h <- maybeToList (syncHash e.kind)
                          ]
                        remoteMetaMap = Map.fromList [(normalise (unPath m.bfmPath), (m.bfmHash, m.bfmSize)) | m <- remoteMeta]
                        localMetaMap = Map.fromList [(normalise (unPath m.bfmPath), (m.bfmHash, m.bfmSize)) | m <- localMeta]

                    lift $ tell "Comparing..."
                    let divergentFiles = findDivergentFiles remoteFileMap remoteMetaMap

                    if null divergentFiles
                        then do
                            layout' <- if isFs then pure Device.LayoutFull else liftIO (Device.readRemoteLayout cwd name)
                            lift $ tell "No remote divergence detected. Proceeding with normal pull..."
                            pullWithCleanup remote layout'
                        else do
                            (mergeCode, mergeOut, mergeErr) <- lift $ gitQuery ["merge", "--no-commit", "--no-ff", Git.remoteTrackingRef name]
                            (_finalMergeCode, _, _) <- lift $ if mergeCode /= ExitSuccess && "refusing to merge unrelated histories" `List.isInfixOf` (mergeOut ++ mergeErr)
                                then do tell "Merging unrelated histories (e.g. first pull)..."; gitQuery ["merge", "--no-commit", "--no-ff", "--allow-unrelated-histories", Git.remoteTrackingRef name]
                                else pure (mergeCode, mergeOut, mergeErr)

                            createConflictDirectories remote divergentFiles localMetaMap

                            lift $ printConflictList divergentFiles localMetaMap
                            lift $ do
                                tell ""
                                tell "To resolve:"
                                tell "  1. Examine files in .bit/conflicts/<path>/"
                                tell "  2. Copy your chosen version to <path>"
                                tell "  3. Run 'bit add <path>'"
                                tell "  4. Run 'bit merge --continue'"
                                tell ""
                                tell "Or abort: 'bit merge --abort'"

-- | Pull with cleanup: abort merge on failure.
pullWithCleanup :: Remote -> Device.RemoteLayout -> BitM ()
pullWithCleanup remote layout = do
    env <- asks id
    result <- liftIO $ try @SomeException (runBitM env (pullNormalImpl remote layout))
    either (\ex -> do
            inProgress <- lift $ Git.isMergeInProgress
            if inProgress
                then lift $ do
                    void $ gitRaw ["merge", "--abort"]
                    tell "Merge aborted. Your working tree is unchanged."
                else lift $ throwIO ex)
        (const $ pure ()) result

-- | Normal pull logic: merge remote into local and sync files.
-- Fetch and verify are already done by the seam; this only does merge + sync.
-- Works for both cloud and filesystem remotes via the tracking ref.
pullNormalImpl :: Remote -> Device.RemoteLayout -> BitM ()
pullNormalImpl remote layout = do
    cwd <- asks envCwd
    isFs <- isFilesystemRemote remote
    let name = remoteName remote
        remoteRoot = remoteUrl remote
        mRemote = if isFs then Nothing else Just remote

    maybeRemoteHash <- lift $ Git.getRemoteTrackingHash name
    case maybeRemoteHash of
        Nothing -> lift $ tellErr "Error: Could not read remote tracking ref."
        Just remoteHash -> do
            oldHash <- lift getLocalHeadE

            case oldHash of
                Nothing -> do
                    lift $ tell $ "Checking out " ++ shortRefDisplay remoteHash ++ " (first pull)"
                    checkoutCode <- lift $ Git.checkoutRemoteAsMain name
                    case checkoutCode of
                        ExitSuccess -> lift $ do
                            syncAllFilesFromHEAD remoteRoot cwd layout mRemote
                            when (layout /= Device.LayoutMetadata) $
                                tell "Syncing binaries... done."
                            void $ Git.updateRemoteTrackingBranchToHash name remoteHash
                        _ -> lift $ tellErr "Error: Failed to checkout remote branch."

                Just localHash -> do
                    -- Try fast-forward first. If local is behind remote, this
                    -- moves the branch pointer without creating a merge commit.
                    (ffCode, _, _) <- lift $ gitQuery
                        ["merge", "--ff-only", Git.remoteTrackingRef name]
                    if ffCode == ExitSuccess
                        then do
                            lift $ do
                                tell $ "Updating " ++ shortRefDisplay localHash ++ ".." ++ shortRefDisplay remoteHash
                                applyMergeToWorkingDir remoteRoot cwd localHash layout mRemote
                                when (layout /= Device.LayoutMetadata) $
                                    tell "Syncing binaries... done."
                                void $ Git.updateRemoteTrackingBranchToHash name remoteHash
                        else do
                            -- Fast-forward failed — histories diverged. Fall back to
                            -- a real merge (--no-commit so we can sync files before committing).
                            (mergeCode, mergeOut, mergeErr) <- lift $ gitQuery
                                ["merge", "--no-commit", Git.remoteTrackingRef name]

                            (finalMergeCode, finalMergeOut, finalMergeErr) <-
                                lift $ if mergeCode /= ExitSuccess && "refusing to merge unrelated histories" `List.isInfixOf` (mergeOut ++ mergeErr)
                                then do tell "Merging unrelated histories..."; gitQuery ["merge", "--no-commit", "--allow-unrelated-histories", Git.remoteTrackingRef name]
                                else pure (mergeCode, mergeOut, mergeErr)

                            case finalMergeCode of
                                ExitSuccess -> do
                                    lift $ do
                                        tell $ "Updating " ++ shortRefDisplay localHash ++ ".." ++ shortRefDisplay remoteHash
                                        tell "Merge made by the 'recursive' strategy."
                                    lift $ void $ gitRaw ["commit", "-m", "Merge remote"]
                                    lift $ do
                                        applyMergeToWorkingDir remoteRoot cwd localHash layout mRemote
                                        when (layout /= Device.LayoutMetadata) $
                                            tell "Syncing binaries... done."
                                    lift $ void $ Git.updateRemoteTrackingBranchToHash name remoteHash
                                _ -> do
                                    lift $ do
                                        tell finalMergeOut
                                        tellErr finalMergeErr
                                        tell "Automatic merge failed."
                                        tell "bit requires you to pick a version for each conflict."
                                        tell ""
                                        tell "Resolving conflicts..."

                                    conflicts <- lift Conflict.getConflictedFilesE
                                    resolutions <- lift $ Conflict.resolveAll conflicts
                                    let total = length resolutions

                                    bitDir' <- asks envBitDir
                                    invalid <- lift $ validateMetadataDir (bitDir' </> "index")
                                    unless (null invalid) $ lift $ do
                                        void $ gitRaw ["merge", "--abort"]
                                        tellErr Conflict.conflictMarkersFatalMessage
                                        throwIO (userError "Invalid metadata")

                                    conflictsNow <- lift Conflict.getConflictedFilesE
                                    when (null conflictsNow) $ lift $ do
                                        void $ gitRaw ["commit", "-m", "Merge remote (resolved " ++ show total ++ " conflict(s))"]
                                        tell $ "Merge complete. " ++ show total ++ " conflict(s) resolved."
                                        applyMergeToWorkingDir remoteRoot cwd localHash layout mRemote
                                        when (layout /= Device.LayoutMetadata) $
                                            tell "Syncing binaries... done."
                                        void $ Git.updateRemoteTrackingBranchToHash name remoteHash

-- ============================================================================
-- Helper types and functions
-- ============================================================================

-- | A file where remote actual content doesn't match remote metadata.
-- Prevents transposition bugs vs bare (FilePath, Hash, Hash, Integer, Integer) tuple.
data DivergentFile = DivergentFile
    { dfPath         :: FilePath
    , dfExpectedHash :: Hash 'MD5
    , dfActualHash   :: Hash 'MD5
    , dfExpectedSize :: Integer
    , dfActualSize   :: Integer
    }
    deriving (Show, Eq)

-- | Find files where remote actual files don't match remote metadata.
findDivergentFiles :: Map.Map FilePath (Hash 'MD5, EntryKind) -> Map.Map FilePath (Hash 'MD5, Integer) -> [DivergentFile]
findDivergentFiles remoteFileMap remoteMetaMap =
    Map.foldlWithKey (\acc filePath (expectedHash, expectedSize) ->
        let normalizedPath = normalise filePath
        in case Map.lookup normalizedPath remoteFileMap of
            Nothing -> acc
            Just (actualHash, entryKind) ->
                case entryKind of
                    File _ actualSize _ ->
                        if actualHash == expectedHash && actualSize == expectedSize
                            then acc
                            else DivergentFile filePath expectedHash actualHash expectedSize actualSize : acc
                    _ -> acc
        ) [] remoteMetaMap

-- | Create conflict directories for divergent files.
createConflictDirectories :: Remote -> [DivergentFile] -> Map.Map FilePath (Hash 'MD5, Integer) -> BitM ()
createConflictDirectories remote divergentFiles localMetaMap = do
    cwd <- asks envCwd
    bitDir <- asks envBitDir
    let conflictsDir = bitDir </> "conflicts"
    lift $ createDirE conflictsDir

    forM_ divergentFiles $ \df -> do
        let conflictDir = conflictsDir </> df.dfPath
        lift $ createDirE conflictDir

        let localPath = cwd </> df.dfPath
        localExists <- lift $ fileExistsE localPath
        when localExists $ lift $ copyFileE localPath (conflictDir </> "LOCAL")

        code <- liftIO $ Transport.copyFromRemote remote (toPosix df.dfPath) (conflictDir </> "REMOTE")
        when (code /= ExitSuccess) $ lift $ tellErr $ "Warning: Could not download remote file: " ++ df.dfPath

        lift $ case Map.lookup (normalise df.dfPath) localMetaMap of
            Just (localHash, localSize) ->
                writeFileAtomicE (conflictDir </> "METADATA_LOCAL") $
                    serializeMetadata (MetaContent localHash localSize)
            Nothing -> writeFileAtomicE (conflictDir </> "METADATA_LOCAL") "hash: (not tracked)\nsize: 0\n"

        lift $ writeFileAtomicE (conflictDir </> "METADATA_REMOTE") $
            serializeMetadata (MetaContent df.dfActualHash df.dfActualSize)

-- | Print conflict list in spec format.
printConflictList :: [DivergentFile] -> Map.Map FilePath (Hash 'MD5, Integer) -> IO ()
printConflictList divergentFiles localMetaMap = do
    putStrLn ""
    putStrLn "✗ Remote divergence detected:"
    putStrLn ""

    forM_ divergentFiles $ \df -> do
        putStrLn $ "  " ++ toPosix df.dfPath ++ ":"

        let localInfo = case Map.lookup (normalise df.dfPath) localMetaMap of
                Just (localHash, localSize) -> (displayHash localHash, show localSize)
                Nothing -> ("(not tracked)", "0")

        putStrLn $ "    Local:           " ++ fst localInfo ++ " (" ++ snd localInfo ++ " bytes)"
        putStrLn $ "    Remote actual:   " ++ displayHash df.dfActualHash ++ " (" ++ show df.dfActualSize ++ " bytes)"
        putStrLn $ "    Remote metadata: " ++ displayHash df.dfExpectedHash ++ " (" ++ show df.dfExpectedSize ++ " bytes)"
        putStrLn $ ""
        putStrLn $ "    Files saved to: .bit/conflicts/" ++ toPosix df.dfPath ++ "/"
        putStrLn ""

    putStrLn "This can happen when:"
    putStrLn "  - Files were modified directly on the remote (not via bit)"
    putStrLn "  - A partial push from another client"
    putStrLn "  - Remote storage corruption"
