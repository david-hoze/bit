{-# LANGUAGE OverloadedRecordDot #-}

-- | The other computer's side of an SSH remote: @bit receive-push@.
--
-- An ordinary @git push@ can't update a branch that is checked out, and the
-- files there are more than git knows about. So the pushing side puts its commit
-- on a side ref, asks here what has to change in the files ('Plan'), has files
-- deleted and moved ('Prepare'), copies the rest with rclone, and at last asks
-- to move the branch ('Finish').
--
-- 'Plan' compares the files as they are now with the pushed commit. That makes a
-- push that was cut off easy to finish: files that arrived need nothing more.
module Bit.Core.Receive (receivePush) where

import Control.Exception (bracket_)
import Control.Monad (unless, when, void, forM_)
import Data.Foldable (traverse_)
import Data.List (sort)
import qualified Data.Set as Set
import qualified System.Directory as Dir
import System.Environment (setEnv, unsetEnv)
import System.Exit (ExitCode(..), exitWith)
import System.FilePath ((</>), takeDirectory)
import System.IO (hPutStrLn, stderr)

import Bit.Core.Init (defaultInitOptions, initializeRepoAt)
import qualified Bit.Device.Identity as Device
import qualified Bit.Git.Run as Git
import Bit.IO.Concurrency (Concurrency(..))
import Bit.Remote (RemoteState(..))
import qualified Bit.Scan.Local as Scan
import qualified Bit.Scan.Verify as Verify
import Bit.Ssh.Protocol
import Bit.Types (FileEntry, ForceMode(..))

-- | Run the internal command with the arguments after its name.
receivePush :: [String] -> IO ()
receivePush args = do
    putStrLn banner
    case args of
        (version : rest) | version == protocolVersion ->
            maybe (die "unknown request") (uncurry answer) (decodeRequest rest)
        _ -> die "the two computers have different versions of bit"

answer :: FilePath -> Request -> IO ()
answer path request = case request of
    Inspect           -> putStrLn . encodeState =<< inspect path
    Init              -> do
        Dir.createDirectoryIfMissing True path
        code <- initializeRepoAt path defaultInitOptions
        when (code /= ExitSuccess) $ die ("could not initialize " ++ path)
    Plan push         -> do
        plan <- snd <$> makePlan path push
        mapM_ (putStrLn . encodePlanItem) plan
    Prepare push      -> prepare path push
    Finish push       -> finish path push
    VerifyFiles depth -> verifyFiles path depth

die :: String -> IO a
die message = do
    hPutStrLn stderr $ "error (on the other computer): " ++ message
    exitWith (ExitFailure 1)

inspect :: FilePath -> IO RemoteState
inspect path = do
    isDir <- Dir.doesDirectoryExist path
    isFile <- Dir.doesFileExist path
    names <- if isDir then sort <$> Dir.listDirectory path else pure []
    pure $ if
        isFile then StateNonBitOccupied [path]
        else if ".bit" `elem` names then StateValidBit
        else if null names then StateEmpty
        else StateNonBitOccupied (take 3 names)

-- | Go to the repository, as every other bit command does.
enterRepo :: FilePath -> IO ()
enterRepo path = do
    hasBit <- Dir.doesPathExist (path </> ".bit")
    unless hasBit $ die (path ++ " is not a bit repository")
    Dir.setCurrentDirectory path
    root <- Dir.getCurrentDirectory
    bitRoot <- Device.resolveBitRoot root
    Git.setIndexPath (bitRoot </> "index")

-- ============================================================================
-- Plan
-- ============================================================================

-- | Enter the repository and compare its files with the pushed commit. Also
-- returns the files found.
makePlan :: FilePath -> PushRequest -> IO ([FileEntry], [PlanItem])
makePlan path push = do
    enterRepo path
    checkBranch push
    let ref = incomingPrefix ++ prCommit push
    headTree <- maybe emptyTree pure (prExpected push)
    (files, filesTree) <- treeOfFiles ref
    changes <- treeDiff ["--name-status", "-M100%"] filesTree ref
    committed <- Set.fromList <$> treeFiles headTree
    wanted <- Set.fromList <$> treeFiles ref

    -- Work that isn't committed there: differs from the last commit and from
    -- the pushed one. What an earlier push that was cut off left is no such work.
    earlier <- filter (/= ref) <$> incomingRefs
    differing <- traverse (fmap Set.fromList . treeDiff ["--name-only", "--no-renames"] filesTree)
        (headTree : ref : earlier)
    let known = committed `Set.union` wanted
        uncommitted = case differing of
            []             -> Set.empty
            (first : rest) -> foldr Set.intersection first rest `Set.intersection` known
    pure (files, planItems committed changes ++ map Blocked (Set.toList uncommitted))

-- | The branch must be main, and where the pushing side last saw it.
checkBranch :: PushRequest -> IO ()
checkBranch push = do
    branch <- gitLine ["symbolic-ref", "-q", "HEAD"]
    when (branch /= Just "refs/heads/main") $
        die "the repository isn't on the branch main"
    merging <- Git.isMergeInProgress
    when merging $ die "a merge is in progress in the repository"
    current <- gitLine ["rev-parse", "-q", "--verify", "refs/heads/main"]
    when (current /= prExpected push) $
        die "the repository got a new commit in the meantime; run the push again"

-- | Read @git diff --name-status -z@ output, from the files there to the pushed
-- commit. A file that only exists there is the user's own and stays.
planItems :: Set.Set FilePath -> [String] -> [PlanItem]
planItems committed = go
  where
    go (('R' : _) : old : new : rest)
        | old `Set.member` committed = MoveFile old new : go rest
        | otherwise                  = CopyFile new : go rest
    go ("D" : path : rest)
        | path `Set.member` committed = DeleteFile path : go rest
        | otherwise                   = go rest
    go (_ : path : rest) = CopyFile path : go rest
    go _ = []

-- | Record the files as they are now as a git tree, without touching the
-- repository's own staging area. Starting from the pushed commit makes git see
-- files that the commit has but .gitignore excludes.
treeOfFiles :: String -> IO ([FileEntry], String)
treeOfFiles ref = do
    indexDir <- Git.getIndexPath
    root <- Dir.getCurrentDirectory
    let scratch = indexDir </> ".git" </> "bit-receive-index"
        dropScratch = do
            exists <- Dir.doesFileExist scratch
            when exists $ Dir.removeFile scratch
    dropScratch
    bracket_ (setEnv "GIT_INDEX_FILE" scratch) (unsetEnv "GIT_INDEX_FILE" >> dropScratch) $ do
        git_ ["read-tree", ref]
        files <- Scan.scanWorkingDir root (Parallel 0)
        mirrorFiles root files
        git_ ["-c", "core.fileMode=false", "add", "-A"]
        tree <- gitLine ["write-tree"]
        maybe (die "could not read the files in the repository") (pure . (,) files) tree

-- | Bring .bit/index up to date with the files.
mirrorFiles :: FilePath -> [FileEntry] -> IO ()
mirrorFiles root files = do
    Scan.writeMetadataFiles root files
    Scan.cleanOrphanMetadata root files

-- ============================================================================
-- Prepare and finish
-- ============================================================================

-- | Delete and move files, before the rest is copied.
prepare :: FilePath -> PushRequest -> IO ()
prepare path push = do
    plan <- snd <$> makePlan path push
    let blocked = [file | Blocked file <- plan]
    case prForce push of
        Force -> pure ()
        _     -> unless (null blocked) $ die (fileList "uncommitted changes in" blocked)
    root <- Dir.getCurrentDirectory
    forM_ [file | DeleteFile file <- plan] $ \file -> do
        Dir.removeFile (root </> file)
        removeEmptyParents root (takeDirectory file)
    forM_ [(old, new) | MoveFile old new <- plan] $ \(old, new) -> do
        Dir.createDirectoryIfMissing True (takeDirectory (root </> new))
        Dir.renameFile (root </> old) (root </> new)
        removeEmptyParents root (takeDirectory old)

removeEmptyParents :: FilePath -> FilePath -> IO ()
removeEmptyParents root dir = unless (dir `elem` ["", ".", "/"]) $ do
    exists <- Dir.doesDirectoryExist (root </> dir)
    names <- if exists then Dir.listDirectory (root </> dir) else pure []
    when (exists && null names) $ do
        Dir.removeDirectory (root </> dir)
        removeEmptyParents root (takeDirectory dir)

-- | Move the branch to the pushed commit, if all its files are in place.
finish :: FilePath -> PushRequest -> IO ()
finish path push = do
    (files, plan) <- makePlan path push
    let missing = concatMap itemPaths plan
    unless (null missing) $
        die (fileList "these files are not as pushed (changed during the push?):" missing
            ++ "\nThe history there was not updated. Run the push again.")
    -- Files copied over SFTP don't keep their mode, so git must not compare it
    git_ ["config", "core.fileMode", "false"]
    git_ ["reset", "-q", "--hard", incomingPrefix ++ prCommit push]
    -- git writes files its own way (line endings), so mirror the real ones
    -- again and have git take note of them
    root <- Dir.getCurrentDirectory
    mirrorFiles root files
    git_ ["add", "-u"]
    incomingRefs >>= traverse_ (\ref -> git_ ["update-ref", "-d", ref])
  where
    itemPaths item = case item of
        CopyFile file   -> [file]
        DeleteFile file -> [file]
        MoveFile old _  -> [old]
        Blocked _       -> []

fileList :: String -> [FilePath] -> String
fileList heading files = heading ++ concatMap ("\n  " ++) (take 10 files)
    ++ if length files > 10 then "\n  and " ++ show (length files - 10) ++ " more" else ""

-- ============================================================================
-- Verify
-- ============================================================================

verifyFiles :: FilePath -> VerifyDepth -> IO ()
verifyFiles path depth = do
    enterRepo path
    root <- Dir.getCurrentDirectory
    (result, sizeOnly) <- case depth of
        VerifyCached -> flip (,) [] <$> Verify.verifyLocalAt root Nothing (Parallel 0)
        VerifyFull   -> Verify.verifyWithAbort root Nothing Scan.HashFull (Parallel 0) Nothing
        VerifySizes  -> Verify.verifyWithAbort root Nothing Scan.HashSizeOnly (Parallel 0) Nothing
    mapM_ (putStrLn . encodeVerifyLine) $
        CheckedFiles result.vrCount : SizeOnlyFiles (length sizeOnly) : map Issue result.vrIssues

-- ============================================================================
-- Git helpers
-- ============================================================================

-- | Run git in the repository; a failure ends the request.
gitOut :: [String] -> IO String
gitOut args = do
    (code, out, err) <- Git.runGitWithOutput args
    case code of
        ExitSuccess -> pure out
        _           -> die ("git " ++ unwords (take 1 args) ++ " failed: " ++ err)

git_ :: [String] -> IO ()
git_ = void . gitOut

-- | The first line of the output, or Nothing if git fails.
gitLine :: [String] -> IO (Maybe String)
gitLine args = do
    (code, out, _) <- Git.runGitWithOutput args
    pure $ case (code, lines out) of
        (ExitSuccess, line : _) -> Just line
        _                       -> Nothing

-- | Compare two trees. Subrepos are left out, as in every other push.
treeDiff :: [String] -> String -> String -> IO [String]
treeDiff options from to = splitNul <$> gitOut
    (["diff", "-z", "--ignore-submodules=all"] ++ options ++ [from, to, "--"])

treeFiles :: String -> IO [FilePath]
treeFiles tree = splitNul <$> gitOut ["ls-tree", "-r", "-z", "--name-only", tree]

emptyTree :: IO String
emptyTree = gitLine ["hash-object", "-t", "tree", "--stdin"]
    >>= maybe (die "could not make an empty tree") pure

incomingRefs :: IO [String]
incomingRefs = lines <$> gitOut ["for-each-ref", "--format=%(refname)", incomingPrefix]

splitNul :: String -> [String]
splitNul s = case break (== '\0') s of
    (field, _ : rest) -> field : splitNul rest
    ("", [])          -> []
    (field, [])       -> [field]
