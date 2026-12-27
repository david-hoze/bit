-- | SSH remotes: a bit repository on another computer, with its files in place.
--
-- Files go through rclone and history through git, both over ssh. What can only
-- be done there, by bit itself, is asked of @bit receive-push@
-- ("Bit.Core.Receive").
module Bit.Core.Ssh
    ( sshRemoteState
    , sshInitialize
    , sshFetchHistory
    , sshSyncFiles
    , sshFinishPush
    , sshVerify
    , sshCopyFlags
    ) where

import Control.Monad (unless, when, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (asks)
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import System.Exit (ExitCode(..), exitWith)
import System.IO (hPutStrLn, stderr)

import qualified Bit.Git.Run as Git
import Bit.IO.Concurrency (Concurrency(..))
import qualified Bit.Rclone.Progress as CopyProgress
import Bit.Remote (Remote, RemoteState(..), remoteAddress, remoteName, remoteUrl)
import qualified Bit.Scan.Local as Scan
import Bit.Scan.Verify (VerifyResult(..))
import Bit.Ssh.Protocol
import Bit.Ssh.Run (runBitThere, sshOptions)
import Bit.Ssh.Target (SshTarget, sshIndexGitUrl, sshRemotePath)
import Bit.Types (BitM, BitEnv(..), ForceMode(..))

-- | Look at the remote folder. Exits if the computer or its bit can't be
-- reached: that must never look like an empty remote.
sshRemoteState :: Remote -> SshTarget -> IO RemoteState
sshRemoteState remote target = do
    reply <- ask remote target Inspect
    maybe (dieUnexpected remote) pure (decodeState =<< firstOf reply)
  where
    firstOf reply = case reply of
        (line : _) -> Just line
        []         -> Nothing

-- | Make the remote folder a bit repository, creating it if needed.
sshInitialize :: Remote -> SshTarget -> IO ()
sshInitialize remote target = void $ ask remote target Init

-- | Fetch the remote's history into its tracking ref. A remote without commits
-- leaves no tracking ref.
sshFetchHistory :: Remote -> SshTarget -> IO ()
sshFetchHistory remote target = do
    void $ Git.addRemote (remoteName remote) (sshIndexGitUrl target)
    gitOverSsh ["fetch", "--prune", remoteName remote]

-- | Bring the files there to the state of the local HEAD. Refuses if that would
-- destroy uncommitted work there, unless forced.
sshSyncFiles :: Remote -> SshTarget -> Maybe String -> ([FilePath] -> BitM ()) -> BitM ()
sshSyncFiles remote target mRemoteHash checkCopies = do
    cwd <- asks envCwd
    forceMode <- asks envForceMode
    mPush <- liftIO $ pushRequest mRemoteHash forceMode
    liftIO $ putStrLn "--- Pushing Changes to Remote ---"
    case mPush of
        Nothing -> liftIO $ putStrLn "Remote is already up to date."
        Just push -> do
            plan <- liftIO $ do
                gitOverSsh ["push", "--quiet", "--force", "--no-verify", "--no-recurse-submodules"
                    , remoteName remote, "HEAD:" ++ incomingPrefix ++ prCommit push]
                mapMaybe decodePlanItem <$> ask remote target (Plan push)
            let copies = [path | CopyFile path <- plan]
                rearranged = length [() | DeleteFile _ <- plan] + length [() | MoveFile _ _ <- plan]
            liftIO $ do
                checkBlocked forceMode [path | Blocked path <- plan]
                checkCommittedHere cwd copies
            unless (null copies) $ checkCopies copies
            liftIO $ do
                when (rearranged > 0) $ do
                    putStrLn $ "Moving or deleting " ++ show rearranged ++ " file(s) on " ++ remoteName remote ++ "..."
                    void $ ask remote target (Prepare push)
                unless (null copies) $ do
                    putStrLn $ "Copying " ++ show (length copies) ++ " file(s) to " ++ remoteName remote ++ "..."
                    progress <- CopyProgress.newSyncProgress (length copies)
                    -- The plan only has files that differ, so copy them all,
                    -- also those with the same size and time.
                    CopyProgress.withSyncProgressReporter progress $
                        CopyProgress.rcloneCopyFilesWithFlags ("--ignore-times" : sshCopyFlags)
                            cwd (remoteUrl remote) copies progress
  where
    checkBlocked Force _ = pure ()
    checkBlocked _ []    = pure ()
    checkBlocked _ paths = do
        hPutStrLn stderr $ "error: " ++ remoteAddress remote ++ " has uncommitted changes that a push would overwrite:"
        mapM_ (hPutStrLn stderr . ("  " ++)) paths
        hPutStrLn stderr "hint: commit them there and run 'bit pull' here, or push with --force to give them up."
        exitWith (ExitFailure 1)

-- | Flags for copying over SSH in either direction. rclone would compare
-- checksums after each file, with a new connection each time. SSH already
-- protects the data on its way, and a push is checked at the end.
sshCopyFlags :: [String]
sshCopyFlags = ["--ignore-checksum"]

-- | Files are sent as they are on disk, so one that isn't committed here can't
-- be sent: it wouldn't match the pushed history.
checkCommittedHere :: FilePath -> [FilePath] -> IO ()
checkCommittedHere cwd copies = unless (null copies) $ do
    files <- Scan.scanWorkingDir cwd (Parallel 0)
    Scan.writeMetadataFiles cwd files
    Scan.cleanOrphanMetadata cwd files
    (_, out, _) <- Git.runGitWithOutput
        ["-c", "core.quotePath=false", "diff", "--name-only", "--no-renames", "--ignore-submodules=all", "HEAD"]
    let changed = Set.fromList (lines out)
        unsaved = filter (`Set.member` changed) copies
    unless (null unsaved) $ do
        hPutStrLn stderr "error: These files have to be sent, but have changes here that aren't committed:"
        mapM_ (hPutStrLn stderr . ("  " ++)) unsaved
        hPutStrLn stderr "hint: Commit the changes, or undo them with 'bit restore', and push again."
        exitWith (ExitFailure 1)

-- | Have the remote check that all files arrived, and move its branch.
sshFinishPush :: Remote -> SshTarget -> Maybe String -> IO ()
sshFinishPush remote target mRemoteHash = do
    -- Nothing in Finish depends on --force: the files are in place or not
    mPush <- pushRequest mRemoteHash NoForce
    maybe (pure ()) (void . ask remote target . Finish) mPush

-- | The request to bring the remote from the given commit to the local HEAD, or
-- Nothing if it's there already.
pushRequest :: Maybe String -> ForceMode -> IO (Maybe PushRequest)
pushRequest mRemoteHash forceMode = do
    mHead <- Git.getLocalHead
    case mHead of
        Nothing -> do
            hPutStrLn stderr "error: There is nothing to push yet. Commit something first."
            exitWith (ExitFailure 1)
        Just commit
            | mRemoteHash == Just commit -> pure Nothing
            | otherwise -> pure (Just (PushRequest commit mRemoteHash forceMode))

-- | Have the remote compare its files with its last commit. Also returns the
-- number of files checked by size only.
sshVerify :: Remote -> SshTarget -> VerifyDepth -> IO (VerifyResult, Int)
sshVerify remote target depth = do
    items <- mapMaybe decodeVerifyLine <$> ask remote target (VerifyFiles depth)
    case [n | CheckedFiles n <- items] of
        (count : _) -> pure
            ( VerifyResult count [issue | Issue issue <- items]
            , sum [n | SizeOnlyFiles n <- items] )
        [] -> dieUnexpected remote

-- ============================================================================
-- Talking to the other computer
-- ============================================================================

-- | Run a request there and return the lines of the reply. Exits if it fails;
-- the other side has then printed why.
ask :: Remote -> SshTarget -> Request -> IO [String]
ask remote target request = do
    (_, setting, _) <- Git.runGitWithOutput ["config", "--get", bitPathKey remote]
    let bitThere = fromMaybe "bit" (firstLine setting)
    (code, out) <- runBitThere bitThere target (encodeRequest (sshRemotePath target) request)
    case (code, parseReply out) of
        (ExitSuccess, Right reply)  -> pure reply
        (_, Left (Just _))          -> dieVersion
        (ExitFailure 255, _)        -> dieWith
            ["fatal: The SSH connection to " ++ remoteAddress remote ++ " failed."
            , "hint: Is the computer on, and does 'ssh' to it work without a password?"]
        (ExitFailure n, Left _) | n `elem` [126, 127] -> dieWith
            [ "fatal: bit was not found on the other computer (" ++ remoteAddress remote ++ ")."
            , "hint: Install it there, or say where it is: bit config " ++ bitPathKey remote ++ " /path/to/bit" ]
        (_, Left Nothing)           -> dieVersion
        (_, Right _)                -> exitWith (ExitFailure 1)
  where
    firstLine s = case lines s of
        (line : _) | not (null line) -> Just line
        _                            -> Nothing
    dieVersion = dieWith
        [ "fatal: The bit on the other computer (" ++ remoteAddress remote ++ ") doesn't fit this one."
        , "hint: Install the same version on both." ]

-- | Git setting that says where bit is on the other computer.
bitPathKey :: Remote -> String
bitPathKey remote = "remote." ++ remoteName remote ++ ".bitpath"

-- | Run git with a network connection. Exits if it fails.
gitOverSsh :: [String] -> IO ()
gitOverSsh args = do
    options <- sshOptions
    (code, _, err) <- Git.runGitWithOutput
        (["-c", "core.sshCommand=" ++ unwords ("ssh" : options)] ++ args)
    when (code /= ExitSuccess) $ dieWith ["fatal: git " ++ unwords (take 1 args) ++ " over SSH failed: " ++ err]

dieUnexpected :: Remote -> IO a
dieUnexpected remote = dieWith ["fatal: Unexpected reply from bit on " ++ remoteAddress remote ++ "."]

dieWith :: [String] -> IO a
dieWith messages = do
    mapM_ (hPutStrLn stderr) messages
    exitWith (ExitFailure 1)
