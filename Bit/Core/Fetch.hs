{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}

module Bit.Core.Fetch
    ( fetch
    , cloudFetch
    , filesystemFetch
    , fetchSshHistory
    , fetchRemoteBundle
    , fetchBundle
    , saveFetchedBundle
    , classifyRemoteState
    , interpretRemoteItems
    , FetchOutcome(..)
    , printFetchBanner
    ) where

import System.FilePath ((</>), takeDirectory)
import Data.List (isPrefixOf)
import Control.Monad (when, void)
import System.Exit (ExitCode(..), exitWith)
import qualified Bit.Git.Run as Git
import qualified Bit.Rclone.Run as Transport
import System.IO (stderr, hPutStrLn)
import Bit.Remote (Remote, remoteName, remoteUrl, remoteSsh, remoteAddress, RemoteState(..), FetchResult(..), RemotePath(..))
import Bit.Types (BitM, BitEnv(..))
import Control.Monad.Trans.Reader (asks)
import Control.Monad.IO.Class (liftIO)
import Bit.Config.Paths (fromCwdPath, bundleCwdPath, bundleForRemote, bundleGitRelPath, fromGitRelPath)
import Bit.Core.Helpers (isFilesystemRemote, withRemote, safeRemove, checkFilesystemRemoteIsRepo)
import System.Directory (copyFile, createDirectoryIfMissing)
import qualified Bit.Core.Ssh as Ssh
import Bit.Ssh.Target (SshTarget)

-- ============================================================================
-- Types
-- ============================================================================

data FetchOutcome
    = UpToDate
    | Updated { foOldHash :: String, foNewHash :: String }
    | FetchedFirst String    -- new hash
    | FetchError String
    deriving (Show, Eq)

-- ============================================================================
-- Fetch operations
-- ============================================================================

fetch :: BitM ()
fetch = withRemote $ \remote -> do
    cwd <- asks envCwd
    isFs <- isFilesystemRemote remote
    case remoteSsh remote of
        Just target -> liftIO $ reportFetch remote (fetchSshHistory remote target)
        Nothing | isFs      -> liftIO $ filesystemFetch cwd remote
                | otherwise -> cloudFetch remote

-- | Fetch from a cloud remote (original flow, unchanged).
cloudFetch :: Remote -> BitM ()
cloudFetch remote = do
    mb <- liftIO $ fetchRemoteBundle remote
    outcome <- liftIO $ saveFetchedBundle remote mb
    liftIO $ renderFetchOutcome remote outcome

-- | Fetch the history of an SSH remote. Exits with a message if it can't be
-- reached or has no repository.
fetchSshHistory :: Remote -> SshTarget -> IO ()
fetchSshHistory remote target = do
    state <- Ssh.sshRemoteState remote target
    case state of
        StateValidBit -> Ssh.sshFetchHistory remote target
        StateEmpty -> do
            hPutStrLn stderr "Aborting: Remote is empty. Run 'bit push' first."
            exitWith (ExitFailure 1)
        _ -> do
            hPutStrLn stderr $ "fatal: " ++ remoteAddress remote ++ " is not a bit repository."
            exitWith (ExitFailure 1)

-- | Fetch from a filesystem remote using named git remote.
-- Returns a FetchOutcome and routes through renderFetchOutcome,
-- so filesystem fetch is silent when up-to-date (same as cloud fetch).
filesystemFetch :: FilePath -> Remote -> IO ()
filesystemFetch _cwd remote = do
    let name = remoteName remote
        rp = RemotePath (remoteUrl remote)
        remotePath = unRemotePath rp

    -- Check if remote has .bit/ directory
    checkFilesystemRemoteIsRepo rp

    -- Ensure git remote URL is current (device may have moved)
    Git.ensureSafeDirectory (remotePath </> ".bit" </> "index")
    void $ Git.addRemote name (remotePath </> ".bit" </> "index")

    reportFetch remote $ do
        -- Native git fetch
        (fetchCode, _fetchOut, fetchErr) <- Git.runGitWithOutput ["fetch", name]
        when (fetchCode /= ExitSuccess) $ do
            hPutStrLn stderr $ "Error fetching from remote: " ++ fetchErr
            exitWith fetchCode

-- | Run a fetch and say what it did to the remote's tracking ref.
reportFetch :: Remote -> IO () -> IO ()
reportFetch remote doFetch = do
    maybeOldHash <- Git.getRemoteTrackingHash (remoteName remote)
    doFetch
    maybeNewHash <- Git.getRemoteTrackingHash (remoteName remote)

    -- Determine outcome and render (silent when up-to-date)
    let outcome = case (maybeOldHash, maybeNewHash) of
            (Just old, Just new) | old == new -> UpToDate
            (Just old, Just new) -> Updated { foOldHash = old, foNewHash = new }
            (Nothing, Just new)  -> FetchedFirst new
            _                    -> FetchError "Could not determine remote state"
    renderFetchOutcome remote outcome

-- ============================================================================
-- Helper functions for fetch operations
-- ============================================================================

-- | Print git-style "From" and "[new branch] main ->" lines to stderr.
printFetchBanner :: String -> String -> IO ()
printFetchBanner fromName refLine = do
    hPutStrLn stderr $ "From " ++ fromName
    hPutStrLn stderr $ " * [new branch]      main       -> " ++ refLine

-- | Classify remote state (empty, valid bit, non-bit, network error)
-- This is domain logic: it knows what .bit/ means and interprets remote contents
classifyRemoteState :: Remote -> IO RemoteState
classifyRemoteState remote =
    either StateNetworkError interpretRemoteItems <$> Transport.listRemoteItems remote 2

-- | Normalize path for comparison (rclone may return backslashes on Windows)
normalizePath :: String -> String
normalizePath = map (\c -> if c == '\\' then '/' else c)

-- | Pure interpretation of remote items into domain state.
-- Valid bit repo: cloud has .bit/bit.bundle; filesystem has .bit/index (no bundle file).
-- Also accept ".bit" with any ".bit/..." path (covers filesystem when Path format varies).
interpretRemoteItems :: [Transport.TransportItem] -> RemoteState
interpretRemoteItems items
    | null items = StateEmpty
    | hasValidBitRepo paths = StateValidBit
    | otherwise = StateNonBitOccupied (take 3 paths)
  where
    paths = map (normalizePath . Transport.tiPath) items
    names = map (normalizePath . Transport.tiName) items
    hasValidBitRepo ps =
        any (`elem` ps) [".bit/bit.bundle", ".bit/index"]
        || any (".bit/" `isPrefixOf`) ps
        || ".bit" `elem` ps
        || ".bit" `elem` names  -- top-level .bit by name (Path may differ)

-- | Download the remote bundle for comparison. Returns temp bundle path or error.
-- This is domain logic: it knows about .bit/ layout and bundle files
fetchBundle :: Remote -> IO FetchResult
fetchBundle remote = do
    let localDest = ".bit/temp_remote.bundle"
    
    result <- Transport.copyFromRemoteDetailed remote ".bit/bit.bundle" localDest
    case result of
        Transport.CopySuccess -> pure (BundleFound localDest)
        Transport.CopyNotFound -> pure RemoteEmpty
        Transport.CopyNetworkError _ -> 
            pure (NetworkError "Network unreachable: Check your internet connection or remote name.")
        Transport.CopyOtherError err -> pure (NetworkError err)

-- | Fetch the remote bundle, classify its state, and return path or Nothing on error.
fetchRemoteBundle :: Remote -> IO (Maybe FilePath)
fetchRemoteBundle remote = do
    -- First check remote state (this also determines if remote exists/is valid)
    remoteState <- classifyRemoteState remote
    
    case remoteState of
        StateEmpty -> do
            hPutStrLn stderr "Aborting: Remote is empty. Run 'bit push' first."
            pure Nothing
        
        StateNonBitOccupied items -> do
            let itemList = unlines $ map ("    " ++) items
            hPutStrLn stderr $ unlines
                [ "fatal: The remote path is not empty and not a bit repository."
                , ""
                , "Found files/directories:"
                , itemList
                , ""
                , "To use a new bit remote, either choose an empty location or push"
                , "to initialize a bit repository at the remote location first."
                ]
            pure Nothing

        StateValidBit -> do
            fetchResult <- fetchBundle remote
            case fetchResult of
                BundleFound bPath -> pure $ Just bPath
                _ -> do
                    hPutStrLn stderr $ unlines
                        [ "fatal: Could not read from remote repository."
                        , ""
                        , "Please make sure you have the correct access rights"
                        , "and the repository exists."
                        ]
                    pure Nothing

        StateNetworkError err ->
            do
                hPutStrLn stderr $ "Aborting: Network error -> " ++ err
                pure Nothing

saveFetchedBundle :: Remote -> Maybe FilePath -> IO FetchOutcome
saveFetchedBundle _remote Nothing = pure (FetchError "No bundle to save")
saveFetchedBundle remote (Just bPath) = do
    let name = remoteName remote
        bundleName = bundleForRemote name
        fetchedPath = fromCwdPath (bundleCwdPath bundleName)
        bundleGitPath = fromGitRelPath (bundleGitRelPath bundleName)

    -- Ensure .git/bundles exists
    createDirectoryIfMissing True (takeDirectory fetchedPath)

    -- Read old tracking ref hash (before overwriting)
    maybeOldHash <- Git.getRemoteTrackingHash name

    -- Copy bundle to per-remote path
    copyFile bPath fetchedPath
    safeRemove bPath

    -- Register bundle as named git remote and fetch objects + refs into refs/remotes/<name>/main
    void $ Git.addRemote name bundleGitPath
    (fetchCode, _, _) <- Git.runGitWithOutput ["fetch", name]

    -- Read new tracking ref hash (populated by git fetch)
    maybeNewHash <- if fetchCode == ExitSuccess
        then Git.getRemoteTrackingHash name
        else Git.getHashFromBundle bundleName  -- fallback

    -- If git fetch didn't update the ref (e.g. bundle has no matching refspec),
    -- manually set it from the bundle hash
    when (fetchCode /= ExitSuccess || maybeNewHash == Nothing) $ do
        mHash <- Git.getHashFromBundle bundleName
        case mHash of
            Just h  -> void $ Git.updateRemoteTrackingBranchToHash name h
            Nothing -> pure ()

    -- Determine outcome
    let effectiveNewHash = case maybeNewHash of
            Just h  -> Just h
            Nothing -> Nothing  -- will be caught below
    case (maybeOldHash, effectiveNewHash) of
        (Just oldHash, Just newHash) | oldHash == newHash -> pure UpToDate
        (Just oldHash, Just newHash) -> pure (Updated { foOldHash = oldHash, foNewHash = newHash })
        (Nothing, Just newHash) -> pure (FetchedFirst newHash)
        _ -> pure (FetchError "Could not extract hash from bundle")


-- | Render fetch outcome to stdout/stderr.
renderFetchOutcome :: Remote -> FetchOutcome -> IO ()
renderFetchOutcome _remote UpToDate = pure ()  -- Silent on up-to-date
renderFetchOutcome _remote (Updated { foOldHash = old, foNewHash = new }) = do
    putStrLn "Scanning remote..."
    putStrLn $ "Updated: " ++ old ++ " -> " ++ new
    putStrLn "Fetch complete."
renderFetchOutcome remote (FetchedFirst newHash) = do
    putStrLn "Scanning remote..."
    printFetchBanner (remoteAddress remote) (remoteName remote ++ "/main")
    putStrLn $ "Fetched: " ++ newHash
    putStrLn "Fetch complete."
renderFetchOutcome _remote (FetchError err) = do
    hPutStrLn stderr $ "Warning: " ++ err
