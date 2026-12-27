{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Bit.Core.Push
    ( push
    , PushOptions(..)
    , EmptyRemotePolicy(..)
    , pushBundle
    , uploadToRemote
    , cleanupTemp
    , syncRemoteFiles
    , RemoteGitKind(..)
    , detectRemoteGitKind
    ) where

import qualified System.Directory as Dir
import qualified Bit.IO.Platform as Platform
import System.FilePath ((</>), takeDirectory)
import Control.Monad (when, unless, void, forM_)
import System.Exit (ExitCode(..), exitWith)
import qualified Bit.Git.Run as Git
import qualified Bit.Rclone.Run as Transport
import Bit.Config.Paths (bundleForRemote, bundleCwdPath, fromCwdPath, bundleGitRelPath, fromGitRelPath)
import Bit.Utils (toPosix)
import qualified Data.List as List
import System.IO (stderr, hPutStrLn)
import Bit.Remote (Remote, remoteName, remoteUrl, remoteSsh, RemoteState(..), FetchResult(..), displayRemote, RemotePath(..))
import Bit.Domain.Plan (RcloneAction(..))
import Bit.Types (BitM, BitEnv(..), ForceMode(..), unPath, Hash(..), HashAlgo(..))
import Control.Monad.Trans.Reader (asks)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import qualified Bit.Rclone.Progress as CopyProgress
import qualified Bit.Scan.Verify as Verify
import Bit.IO.Concurrency (Concurrency(..))
import Bit.IO.Platform (copyFile)
import Bit.Core.Helpers
    ( AncestorQuery(..)
    , isFilesystemRemote
    , withRemote
    , getLocalHeadE
    , checkIsAheadE
    , tell
    , tellErr
    , printVerifyIssue
    , safeRemove
    )
import Bit.Core.Init (initializeRemoteRepoAt)
import qualified Bit.Scan.Local as Scan
import Bit.Rclone.Sync (deriveActions, executeCommand)
import Bit.Core.Fetch (classifyRemoteState, fetchBundle)
import qualified Bit.Device.Identity as Device
import Bit.CAS (casBlobPath, hasBlobInCas)
import Bit.Config.Metadata (parseMetadataFile, MetaContent(..))
import Bit.CDC.Manifest (readManifestFromCas, casManifestPath)
import Bit.CDC.Types (ChunkRef(..), ChunkManifest(..))
import qualified Data.Set as Set
import Data.Set (Set)
import Bit.Remote.ChunkIndex (queryRemoteBlobs)
import Bit.Remote.PushedBlobsCache (readPushedBlobs, writePushedBlobs)
import qualified Bit.Core.Locks as Locks
import qualified Bit.Core.Ssh as Ssh
import Bit.Ssh.Target (SshTarget)
import Data.Foldable (traverse_)
import Data.Maybe (isJust)

-- ============================================================================
-- Push seam: the only difference between cloud and filesystem push
-- ============================================================================

-- | Transport seam for push. Exactly the operations that differ between the
-- transports: cloud (bundle-based), filesystem (git-native) and SSH. Everything
-- else — ancestry checks, force modes, locks, verification — is shared code.
data PushSeam = PushSeam
    { ptFetchHistory :: IO (Maybe String)          -- ^ Fetch remote history, return remote hash
    , ptSyncFiles    :: Maybe String -> Device.RemoteLayout -> BitM ()
                                                   -- ^ Sync files, given the remote hash
    , ptPushMetadata :: Maybe String -> IO ()      -- ^ Push metadata after file sync, given the remote hash
    }

-- | What to do with an empty or missing folder of a remote used before. Most
-- likely its drive isn't mounted, and a new repository would end up on this disk.
data EmptyRemotePolicy = StopIfUsedBefore | InitializeAgain

data PushOptions = PushOptions
    { pushMetadataOnly :: Bool
    , pushEmptyRemote  :: EmptyRemotePolicy
    }

-- | Build a cloud push seam (bundle-based metadata transport via rclone).
mkCloudSeam :: Remote -> PushSeam
mkCloudSeam remote = PushSeam
    { ptFetchHistory = cloudFetchHistory remote
    , ptSyncFiles    = syncRemoteFiles
    , ptPushMetadata = \_ -> cloudPushMetadata remote
    }

-- | Build a filesystem push seam (native git fetch/pull for metadata transport).
mkFilesystemSeam :: FilePath -> Remote -> PushSeam
mkFilesystemSeam cwd remote = PushSeam
    { ptFetchHistory = filesystemFetchHistory cwd remote
    , ptSyncFiles    = syncRemoteFiles
    , ptPushMetadata = \_ -> filesystemPushMetadata cwd remote
    }

-- | Build an SSH push seam. History and files reach the other computer over
-- ssh, and bit there moves its own branch when the files are in place.
mkSshSeam :: Remote -> SshTarget -> PushSeam
mkSshSeam remote target = PushSeam
    { ptFetchHistory = do
        Ssh.sshFetchHistory remote target
        Git.getRemoteTrackingHash (remoteName remote)
    , ptSyncFiles = \mRemoteHash _layout -> do
        cwd <- asks envCwd
        Ssh.sshSyncFiles remote target mRemoteHash $ \copyPaths -> do
            refuseLockedFiles remote copyPaths
            liftIO $ verifyPossession cwd copyPaths
    , ptPushMetadata = Ssh.sshFinishPush remote target
    }

-- | Build a git-native push seam for metadata-only remotes (GitHub, GitLab, bare repos).
-- Uses git fetch/push directly against the remote URL.
mkGitSeam :: Remote -> PushSeam
mkGitSeam remote = PushSeam
    { ptFetchHistory = do
        let name = remoteName remote
        (code, _, _) <- Git.runGitWithOutput ["fetch", name]
        if code == ExitSuccess
            then Git.getRemoteTrackingHash name
            else pure Nothing
    , ptSyncFiles = syncRemoteFiles
    , ptPushMetadata = \_ -> do
        let name = remoteName remote
        (code, _, err) <- Git.runGitWithOutput ["push", name, "main"]
        when (code /= ExitSuccess) $ do
            hPutStrLn stderr $ "error: git push failed: " ++ err
            exitWith code
    }

-- ============================================================================
-- Cloud seam implementations
-- ============================================================================

-- | Cloud: download bundle, register as git remote, read tracking hash.
cloudFetchHistory :: Remote -> IO (Maybe String)
cloudFetchHistory remote = do
    let name = remoteName remote
        bundleName = bundleForRemote name
        fetchedPath = fromCwdPath (bundleCwdPath bundleName)
        bundleGitPath = fromGitRelPath (bundleGitRelPath bundleName)
    result <- fetchBundle remote
    case result of
        BundleFound bPath -> do
            Dir.createDirectoryIfMissing True (takeDirectory fetchedPath)
            copyFile bPath fetchedPath
            safeRemove bPath
            -- Register bundle as named git remote and fetch objects + refs
            void $ Git.addRemote name bundleGitPath
            (fetchCode, _, _) <- Git.runGitWithOutput ["fetch", name]
            if fetchCode == ExitSuccess
                then Git.getRemoteTrackingHash name
                else Git.getHashFromBundle bundleName  -- fallback
        _ -> pure Nothing

-- | Cloud: create bundle at per-remote path and upload to remote.
-- The local copy persists so bit status can compare against it.
cloudPushMetadata :: Remote -> IO ()
cloudPushMetadata remote = do
    let name = remoteName remote
        bundleName = bundleForRemote name
        bundlePath = fromCwdPath (bundleCwdPath bundleName)
    -- Ensure bundles directory exists
    Dir.createDirectoryIfMissing True (takeDirectory bundlePath)
    code <- Git.createBundle bundleName
    case code of
        ExitSuccess -> uploadToRemote bundlePath remote
        _ -> do hPutStrLn stderr "Error creating bundle"
                exitWith (ExitFailure 1)

-- ============================================================================
-- Filesystem seam implementations
-- ============================================================================

-- | Filesystem: register remote index as git remote, fetch, read tracking hash.
filesystemFetchHistory :: FilePath -> Remote -> IO (Maybe String)
filesystemFetchHistory _cwd remote = do
    let name = remoteName remote
        remotePath = remoteUrl remote
    -- Ensure git remote URL is current (device may have moved)
    Git.ensureSafeDirectory (remotePath </> ".bit" </> "index")
    void $ Git.addRemote name (remotePath </> ".bit" </> "index")
    -- Native git fetch
    (fetchCode, _, fetchErr) <- Git.runGitWithOutput ["fetch", name]
    when (fetchCode /= ExitSuccess) $ do
        hPutStrLn stderr $ "Error fetching from remote: " ++ fetchErr
        exitWith fetchCode
    Git.getRemoteTrackingHash name

-- | Filesystem: pull local metadata into remote's index via git pull --ff-only.
-- Disables filemode checks: the remote may be on a filesystem (NTFS, FAT,
-- WSL /mnt/c) that doesn't support Unix permissions, causing spurious
-- mode-change diffs that block the pull.
filesystemPushMetadata :: FilePath -> Remote -> IO ()
filesystemPushMetadata _cwd remote = do
    let remotePath = remoteUrl remote
        remoteIndex = remotePath </> ".bit" </> "index"
    Git.ensureSafeDirectory remoteIndex
    localIndexPath <- Git.getIndexPath
    let localIndexGit = localIndexPath </> ".git"
    void $ Git.runGitAt remoteIndex ["config", "core.fileMode", "false"]
    (code, _, err) <- Git.runGitAt remoteIndex
        ["pull", "--ff-only", localIndexGit, "main"]
    when (code /= ExitSuccess) $ do
        hPutStrLn stderr $ "error: Failed to update remote metadata: " ++ err
        exitWith (ExitFailure 1)
    -- git pull --ff-only checks out files with normalized line endings
    -- (e.g. LF from eol=lf in .gitattributes), but the remote working
    -- tree has the original bytes (CRLF on Windows).  Scan the remote
    -- working tree to overwrite the checkout with byte-for-byte copies,
    -- then git add -u to update the stat cache so git knows the CRLF
    -- files normalize to the same LF blobs already committed.
    remoteFiles <- Scan.scanWorkingDir remotePath (Parallel 0)
    Scan.writeMetadataFiles remotePath remoteFiles
    Scan.cleanOrphanMetadata remotePath remoteFiles
    void $ Git.runGitAt remoteIndex ["add", "-u"]

-- ============================================================================
-- Filesystem metadata-only seam
-- ============================================================================

-- | What kind of git repository (if any) exists at a filesystem path.
data RemoteGitKind
    = RemoteIsEmpty      -- ^ Nothing there (or nonexistent)
    | RemoteIsPlainGit   -- ^ Non-bare git repo (has .git/ subdirectory), no .bit/
    | RemoteIsBareGit    -- ^ Bare git repo (HEAD at root, no .git/ subdir), no .bit/
    | RemoteIsBitRepo    -- ^ Bit repo (has .bit/ directory)
    deriving (Eq, Show)

-- | Detect what kind of git repository exists at a filesystem path.
-- Checks .bit/ first (takes priority — a dir with both .bit/ and .git/ is a bit repo).
-- Distinguishes bare from non-bare: bare repos have HEAD at root but no .git/ subdir.
detectRemoteGitKind :: FilePath -> IO RemoteGitKind
detectRemoteGitKind path = do
    exists <- Dir.doesDirectoryExist path
    if not exists then pure RemoteIsEmpty
    else do
        hasBitDir <- Dir.doesDirectoryExist (path </> ".bit")
        if hasBitDir then pure RemoteIsBitRepo
        else do
            hasGitDir <- Dir.doesDirectoryExist (path </> ".git")
            hasHead <- Dir.doesFileExist (path </> "HEAD")
            if hasGitDir then pure RemoteIsPlainGit
            else if hasHead then pure RemoteIsBareGit
            else pure RemoteIsEmpty

-- | Target git directory for a filesystem metadata-only remote.
-- Bit repos: the remote's .bit/index directory.
-- All others (plain git, bare git): the remote path itself.
remoteGitTarget :: RemoteGitKind -> FilePath -> FilePath
remoteGitTarget RemoteIsBitRepo remotePath = remotePath </> ".bit" </> "index"
remoteGitTarget _               remotePath = remotePath

-- | Build a filesystem metadata-only push seam.
-- Detects what's at the remote path and adapts:
--   - Nothing: initialize a plain git repo, then pull-based push
--   - Plain git repo: git pull --ff-only at remote path (avoids checked-out branch issue)
--   - Bare git repo: git push (bare repos accept pushes, no work tree for pull)
--   - Bit repo: git pull --ff-only at remote's .bit/index
mkFilesystemMetadataSeam :: FilePath -> Remote -> PushSeam
mkFilesystemMetadataSeam _cwd remote = PushSeam
    { ptFetchHistory = do
        let name = remoteName remote
            remotePath = remoteUrl remote
        kind <- detectRemoteGitKind remotePath
        case kind of
            RemoteIsEmpty -> pure Nothing  -- first push, no history yet
            _ -> do
                let target = remoteGitTarget kind remotePath
                Git.ensureSafeDirectory target
                void $ Git.addRemote name target
                (code, _, _) <- Git.runGitWithOutput ["fetch", name]
                if code == ExitSuccess
                    then Git.getRemoteTrackingHash name
                    else pure Nothing
    , ptSyncFiles = syncRemoteFiles
    , ptPushMetadata = \_ -> do
        let name = remoteName remote
            remotePath = remoteUrl remote
        kind <- detectRemoteGitKind remotePath
        -- Initialize a plain git repo if nothing exists yet
        when (kind == RemoteIsEmpty) $ do
            Dir.createDirectoryIfMissing True remotePath
            (code, _, err) <- Git.runGitAt remotePath ["init", "-b", "main"]
            when (code /= ExitSuccess) $ do
                hPutStrLn stderr $ "error: Failed to initialize remote: " ++ err
                exitWith code
        let target = remoteGitTarget kind remotePath
        Git.ensureSafeDirectory target
        void $ Git.addRemote name target
        case kind of
            -- Bare repos accept git push (no checked-out branch problem)
            RemoteIsBareGit -> do
                (code, _, err) <- Git.runGitWithOutput ["push", name, "main"]
                when (code /= ExitSuccess) $ do
                    hPutStrLn stderr $ "error: Failed to push to bare remote: " ++ err
                    exitWith (ExitFailure 1)
            -- Non-bare repos: use pull-based push to avoid checked-out branch issue.
            -- See "The git push Antipattern" in push-pull.md.
            _ -> do
                localIndexPath <- Git.getIndexPath
                let localIndexGit = localIndexPath </> ".git"
                -- Disable filemode checks: remote may be on NTFS/FAT/WSL where
                -- permissions differ, causing spurious mode-change diffs.
                void $ Git.runGitAt target ["config", "core.fileMode", "false"]
                (code, _, err) <- Git.runGitAt target
                    ["pull", "--ff-only", localIndexGit, "main"]
                when (code /= ExitSuccess) $ do
                    hPutStrLn stderr $ "error: Failed to update remote metadata: " ++ err
                    exitWith (ExitFailure 1)
    }

-- ============================================================================
-- Unified push entry point
-- ============================================================================

push :: PushOptions -> BitM ()
push opts = withRemote $ \remote -> do
    cwd <- asks envCwd

    -- Read layout for all remote types
    mType <- liftIO $ Device.readRemoteType cwd (remoteName remote)
    isFs <- isFilesystemRemote remote
    rawLayout <- liftIO $ Device.readRemoteLayout cwd (remoteName remote)
    -- Seam selection uses the real layout; sync decisions use the effective layout
    let layout = if pushMetadataOnly opts then Device.LayoutMetadata else rawLayout

    -- 1. Detect transport mode and build seam (based on real remote config)
    let seam = case (mType, rawLayout) of
            _ | Just target <- remoteSsh remote -> mkSshSeam remote target
            (Just Device.RemoteGit, _)       -> mkGitSeam remote
            (_, Device.LayoutMetadata)        -> case mType of
                Just Device.RemoteCloud       -> mkCloudSeam remote
                _ | isFs                      -> mkFilesystemMetadataSeam cwd remote
                _                             -> mkGitSeam remote
            _ | isFs                          -> mkFilesystemSeam cwd remote
            _                                 -> mkCloudSeam remote

    -- An SSH remote is a repository that someone works in: its history must not
    -- name files that aren't there.
    when (isJust (remoteSsh remote) && pushMetadataOnly opts) $ liftIO $ do
        hPutStrLn stderr "error: --metadata-only can't be used to push to an SSH remote."
        hPutStrLn stderr "hint: 'bit remote add <name> <url> --metadata-only' adds one that only gets the history."
        exitWith (ExitFailure 1)

    -- 3. For git/metadata-only remotes, skip classifyRemoteState (uses rclone listing).
    -- Instead, try fetch directly and dispatch based on result.
    -- Use rawLayout for dispatch (seam selection matches remote config).
    if rawLayout == Device.LayoutMetadata || rawLayout == Device.LayoutBare
        then do
            liftIO $ putStrLn $ "Pushing metadata to: " ++ displayRemote remote
            preHash <- liftIO $ Git.getRemoteTrackingHash (remoteName remote)
            when (isFs && isJust preHash) $ liftIO $ do
                kind <- detectRemoteGitKind (remoteUrl remote)
                when (kind == RemoteIsEmpty) $ checkEmptyRemote remote (pushEmptyRemote opts)
            mRemoteHash <- liftIO $ ptFetchHistory seam
            case mRemoteHash of
                Just _ -> processExistingRemote remote seam preHash mRemoteHash layout
                Nothing -> executePush seam remote Nothing layout
        else do
            -- Classify remote state (works for both cloud and filesystem via rclone)
            liftIO $ putStrLn $ "Inspecting remote: " ++ displayRemote remote
            state <- liftIO $ maybe (classifyRemoteState remote) (Ssh.sshRemoteState remote) (remoteSsh remote)

            -- 4. Handle states
            case state of
                StateEmpty -> do
                    usedBefore <- liftIO $ isJust <$> Git.getRemoteTrackingHash (remoteName remote)
                    when (usedBefore && (isFs || isJust (remoteSsh remote))) $
                        liftIO $ checkEmptyRemote remote (pushEmptyRemote opts)
                    liftIO $ putStrLn "Remote is empty. Initializing..."
                    liftIO $ traverse_ (Ssh.sshInitialize remote) (remoteSsh remote)
                    -- Filesystem: create and initialize remote repo structure
                    when isFs $ liftIO $ do
                        let remotePath = remoteUrl remote
                        Platform.createDirectoryIfMissing True remotePath
                        void $ initializeRemoteRepoAt (RemotePath remotePath)
                    executePush seam remote Nothing layout

                StateValidBit -> do
                    liftIO $ putStrLn "Remote is a bit repo. Checking history..."
                    preHash <- liftIO $ Git.getRemoteTrackingHash (remoteName remote)
                    mRemoteHash <- liftIO $ ptFetchHistory seam
                    case mRemoteHash of
                        Just _ -> processExistingRemote remote seam preHash mRemoteHash layout
                        Nothing -> executePush seam remote Nothing layout

                StateNonBitOccupied samples -> handleNonBit seam remote samples layout

                StateNetworkError err ->
                    liftIO $ hPutStrLn stderr $ "Aborting: Network error -> " ++ err

-- | Called for a remote used before whose folder is empty or missing.
checkEmptyRemote :: Remote -> EmptyRemotePolicy -> IO ()
checkEmptyRemote _ InitializeAgain = pure ()
checkEmptyRemote remote StopIfUsedBefore = do
    hPutStrLn stderr $ "error: Remote " ++ displayRemote remote ++ " was used before, but its folder is now empty or missing."
    hPutStrLn stderr "Its drive or network share is probably not mounted. Nothing was written."
    hPutStrLn stderr "hint: To start a new repository there, run the push with --init."
    exitWith (ExitFailure 1)

-- ============================================================================
-- Push state handlers
-- ============================================================================

-- | Handle existing remote with history. Performs ancestry checks and
-- force mode logic using the pre-fetch and post-fetch tracking hashes.
processExistingRemote :: Remote -> PushSeam -> Maybe String -> Maybe String -> Device.RemoteLayout -> BitM ()
processExistingRemote remote seam preHash mRemoteHash layout = do
    fMode <- asks envForceMode
    case fMode of
        Force -> do
            lift $ tellErr "Warning: --force used. Overwriting remote history..."
            executePush seam remote mRemoteHash layout

        ForceWithLease -> case (preHash, mRemoteHash) of
            (Just pre, Just post) | pre == post -> do
                lift $ tell "Remote check passed (--force-with-lease). Proceeding..."
                executePush seam remote mRemoteHash layout
            (Nothing, _) -> do
                lift $ tellErr "Warning: No previous tracking ref. Proceeding..."
                executePush seam remote mRemoteHash layout
            (Just _, Just _) -> liftIO $ do
                hPutStrLn stderr "---------------------------------------------------"
                hPutStrLn stderr "ERROR: Remote has changed since last fetch!"
                hPutStrLn stderr "Someone else pushed to the remote."
                hPutStrLn stderr "Run 'bit fetch' to update your local view."
                hPutStrLn stderr "---------------------------------------------------"
                exitWith (ExitFailure 1)
            (_, Nothing) -> liftIO $ do
                hPutStrLn stderr "Error: Could not determine remote state."
                exitWith (ExitFailure 1)

        NoForce -> do
            maybeLocalHash <- lift getLocalHeadE
            case (maybeLocalHash, mRemoteHash) of
                (Just lHash, Just rHash) -> do
                    isAhead <- lift $ checkIsAheadE (AncestorQuery { aqAncestor = rHash, aqDescendant = lHash })
                    if isAhead
                        then do
                            lift $ tell "Remote check passed. Proceeding with push..."
                            executePush seam remote mRemoteHash layout
                        else liftIO $ do
                            hPutStrLn stderr "---------------------------------------------------"
                            hPutStrLn stderr "error: Remote history has diverged or is ahead!"
                            hPutStrLn stderr "Please run 'bit pull' before pushing."
                            hPutStrLn stderr "---------------------------------------------------"
                            exitWith (ExitFailure 1)
                _ -> liftIO $ do
                    hPutStrLn stderr "Error: Could not extract hashes for comparison."
                    exitWith (ExitFailure 1)

-- | Handle non-bit-occupied remote. Only --force allows overwriting.
handleNonBit :: PushSeam -> Remote -> [String] -> Device.RemoteLayout -> BitM ()
handleNonBit seam remote samples layout = do
    fMode <- asks envForceMode
    case fMode of
        Force -> do
            liftIO $ hPutStrLn stderr "Warning: --force used. Overwriting non-bit remote..."
            liftIO $ traverse_ (Ssh.sshInitialize remote) (remoteSsh remote)
            executePush seam remote Nothing layout
        _ -> liftIO $ do
            hPutStrLn stderr "-------------------------------------------------------"
            hPutStrLn stderr "[!] STOP: Remote is NOT a bit repository!"
            hPutStrLn stderr $ "Found existing files: " ++ List.intercalate ", " samples
            hPutStrLn stderr "To initialize anyway (destructive): bit push --force"
            hPutStrLn stderr "-------------------------------------------------------"
            when (isJust (remoteSsh remote)) $ exitWith (ExitFailure 1)

-- ============================================================================
-- Push execution (shared code for both transports)
-- ============================================================================

-- | Execute a push: sync files, push metadata, update local tracking ref.
-- mRemoteHash: the remote's HEAD hash (Nothing for first push / empty remote).
executePush :: PushSeam -> Remote -> Maybe String -> Device.RemoteLayout -> BitM ()
executePush seam remote mRemoteHash layout = do
    unless (layout == Device.LayoutMetadata) $
        ptSyncFiles seam mRemoteHash layout
    -- Skip metadata push when remote is already at our HEAD (avoids slow
    -- no-op git pull over network paths like \\tsclient\...)
    localHead <- liftIO getLocalHeadE
    let alreadyAtHead = case (localHead, mRemoteHash) of
            (Just lh, Just rh) -> lh == rh
            _                  -> False
    unless alreadyAtHead $ liftIO $ do
        putStrLn "Updating remote metadata..."
        ptPushMetadata seam mRemoteHash
    liftIO $ void $ Git.updateRemoteTrackingBranchToHead (remoteName remote)
    liftIO $ putStrLn "Push complete."

-- ============================================================================
-- File sync: derive actions from git metadata diff, execute via rclone
-- Always upload binaries to remote CAS; for full layout also sync readable paths.
-- ============================================================================

syncRemoteFiles :: Maybe String -> Device.RemoteLayout -> BitM ()
syncRemoteFiles mRemoteHash layout = withRemote $ \remote -> do
    cwd <- asks envCwd
    bitDir <- asks envBitDir
    let indexDir = bitDir </> "index"
    actions <- liftIO $ deriveActions mRemoteHash "HEAD"
    liftIO $ putStrLn "--- Pushing Changes to Remote ---"
    if null actions
        then liftIO $ putStrLn "Remote is already up to date."
        else do
            let (copies, others) = List.partition isCopy actions
                copyPaths = [unPath src | Copy src _ <- copies]
            -- Lock enforcement: refuse to push files locked by another owner,
            -- unless --force. Skipped for metadata-only remotes (no rclone locks).
            unless (layout == Device.LayoutMetadata || null copyPaths) $ refuseLockedFiles remote copyPaths
            -- Proof of possession: verify only the files being synced
            unless (null copyPaths || layout == Device.LayoutMetadata) $ liftIO $ verifyPossession cwd copyPaths
            -- Upload the files' blobs to the remote CAS (both full and bare).
            -- Only solid mode populates the local CAS, so in lite mode there is
            -- usually nothing to upload and this step is skipped.
            -- TODO: Full layout then syncs same files to readable paths (double bandwidth).
            --       Future optimization: skip CAS upload for files that already exist at readable path.
            localBlobs <- liftIO $ mconcat <$> mapM (collectCasBlobs indexDir (bitDir </> "cas")) copyPaths
            unless (Set.null (cbBlobs localBlobs) && Set.null (cbManifests localBlobs)) $
                liftIO $ uploadCasBlobs bitDir remote localBlobs
            -- Full layout: also sync readable paths and apply move/delete.
            -- Bare layout: no readable tree, so Move/Delete are intentionally not applied.
            when (layout == Device.LayoutFull) $ do
                let copyPathsPosix = map toPosix copyPaths
                unless (null copyPaths) $ liftIO $
                    putStrLn $ "Copying " ++ show (length copyPaths) ++ " file(s) to " ++ remoteName remote ++ "..."
                progress <- liftIO $ CopyProgress.newSyncProgress (length actions)
                liftIO $ CopyProgress.withSyncProgressReporter progress $ do
                    unless (null copyPathsPosix) $
                        CopyProgress.rcloneCopyFiles cwd (remoteUrl remote) copyPathsPosix progress
                    forM_ others $ \a -> do
                        executeCommand cwd remote a
                        CopyProgress.incrementFilesComplete progress
  where
    isCopy (Copy _ _) = True
    isCopy _          = False

-- | Stop if someone else has locked a file to be pushed, unless forced.
refuseLockedFiles :: Remote -> [FilePath] -> BitM ()
refuseLockedFiles remote copyPaths = do
    forceMode <- asks envForceMode
    when (forceMode == NoForce) $ do
        blocked <- liftIO $ Locks.locksBlockingPush remote copyPaths
        unless (null blocked) $ liftIO $ do
            hPutStrLn stderr "error: refusing to push files locked by another owner:"
            forM_ blocked $ \(p, who) ->
                hPutStrLn stderr $ "  " ++ p ++ " -- locked by " ++ who
            hPutStrLn stderr "hint: coordinate with the owner, run 'bit unlock', or push with --force to override."
            exitWith (ExitFailure 1)

-- | Proof of possession: stop if a file to be pushed doesn't match its metadata.
verifyPossession :: FilePath -> [FilePath] -> IO ()
verifyPossession cwd copyPaths = do
    putStrLn $ "Verifying " ++ show (length copyPaths) ++ " file(s) to sync..."
    result <- Verify.verifyFiles cwd copyPaths
    unless (null result.vrIssues) $ do
        hPutStrLn stderr $ "error: Working tree does not match metadata (" ++ show (length result.vrIssues) ++ " issues)."
        mapM_ (printVerifyIssue id) result.vrIssues
        hPutStrLn stderr "hint: Run 'bit verify' to see all mismatches."
        hPutStrLn stderr "hint: Run 'bit add' to update metadata, or 'bit restore' to restore files."
        exitWith (ExitFailure 1)

-- | What a push can upload to the remote CAS: only content that is actually in
-- the local CAS.
data CasBlobs = CasBlobs
    { cbBlobs     :: Set (Hash 'MD5)  -- ^ Chunk hashes, or whole-file hashes if unchunked
    , cbManifests :: Set (Hash 'MD5)  -- ^ Whole-file hashes of chunked files
    }

instance Semigroup CasBlobs where
    CasBlobs b1 m1 <> CasBlobs b2 m2 = CasBlobs (b1 <> b2) (m1 <> m2)

instance Monoid CasBlobs where
    mempty = CasBlobs Set.empty Set.empty

-- | Collect the local CAS blobs a file resolves to: its chunks and manifest if
-- chunked, else its whole blob. Empty for text files and for files whose blob is
-- not in the local CAS (lite mode).
collectCasBlobs :: FilePath -> FilePath -> FilePath -> IO CasBlobs
collectCasBlobs indexDir casDir filePath =
    parseMetadataFile (indexDir </> filePath) >>= \case
        Nothing -> pure mempty
        Just mc -> do
            let h = metaHash mc
            readManifestFromCas casDir h >>= \case
                Just manifest -> pure $
                    CasBlobs (Set.fromList (map crHash (cmChunks manifest))) (Set.singleton h)
                Nothing -> do
                    exists <- hasBlobInCas casDir h
                    pure $ if exists then CasBlobs (Set.singleton h) Set.empty else mempty

-- | Upload blobs the remote CAS lacks (manifests always), then record them in
-- the local pushed-blobs cache.
uploadCasBlobs :: FilePath -> Remote -> CasBlobs -> IO ()
uploadCasBlobs bitDir remote (CasBlobs blobs manifests) = do
    -- Consult the local pushed-blobs cache first (spec Option C); fall back to
    -- an O(remote-size) `rclone lsf` only on a cache miss.
    remoteBlobs <- readPushedBlobs bitDir (remoteName remote) >>= \case
        Just cached -> do
            putStrLn $ "Using local blob cache (" ++ show (Set.size cached)
                ++ " blob(s) known on remote)..."
            pure cached
        Nothing -> do
            putStrLn "Querying remote CAS for dedup..."
            queryRemoteBlobs remote
    let (alreadyThere, newBlobs) = Set.partition (`Set.member` remoteBlobs) blobs
        casRelPaths = map (casBlobPath "cas") (Set.toList newBlobs)
            ++ map (casManifestPath "cas") (Set.toList manifests)
    putStrLn $ "Uploading " ++ show (length casRelPaths) ++ " file(s) to CAS"
        ++ (if Set.null alreadyThere
            then ""
            else " (" ++ show (Set.size alreadyThere) ++ " already on remote)")
        ++ "..."
    -- Batch upload: one rclone subprocess with --files-from.
    -- CAS chunks are small (~128KB), so latency dominates — use high parallelism.
    unless (null casRelPaths) $ do
        progress <- CopyProgress.newSyncProgress (length casRelPaths)
        CopyProgress.withSyncProgressReporter progress $
            CopyProgress.rcloneCopyFilesWithFlags ["--transfers", "32"]
                bitDir (remoteUrl remote) casRelPaths progress
    -- A failed upload throws, so here every blob in the set is on the remote.
    writePushedBlobs bitDir (remoteName remote) (remoteBlobs `Set.union` blobs)

-- ============================================================================
-- Bundle helpers (cloud transport)
-- ============================================================================

-- | Push the git bundle to remote. Uses bracket to ensure temp bundle cleanup.
pushBundle :: Remote -> IO ()
pushBundle remote = do
    let name = remoteName remote
        bundleName = bundleForRemote name
        bundlePath = fromCwdPath (bundleCwdPath bundleName)
    -- Ensure bundles directory exists
    Dir.createDirectoryIfMissing True (takeDirectory bundlePath)
    code <- Git.createBundle bundleName
    case code of
        ExitSuccess -> uploadToRemote bundlePath remote
        _ -> do hPutStrLn stderr "Error creating bundle"
                exitWith (ExitFailure 1)

-- | Upload a bundle file to the remote.
uploadToRemote :: FilePath -> Remote -> IO ()
uploadToRemote src remote = do
    putStrLn "Uploading bundle to remote..."
    rCode <- Transport.copyToRemote src remote ".bit/bit.bundle"
    case rCode of
        ExitSuccess -> putStrLn "Metadata push complete."
        _ -> do hPutStrLn stderr "Error uploading bundle."
                exitWith (ExitFailure 1)

-- | Helper for cleanup that doesn't crash if the file was never made.
cleanupTemp :: FilePath -> IO ()
cleanupTemp filePath = do
    exists <- Dir.doesFileExist filePath
    when exists (Dir.removeFile filePath)
