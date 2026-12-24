{-# LANGUAGE ScopedTypeVariables #-}

module Bit.Core.Submodule
  ( registerSubrepos
  , syncSubmoduleToWorkingDirectory
  , rewriteGitlinkPath
  , submodule
  ) where

import System.FilePath ((</>), isAbsolute, joinPath, makeRelative, normalise, splitDirectories)
import System.IO (hPutStrLn, stderr)
import System.Exit (ExitCode(..))
import qualified System.Directory as Dir
import qualified Bit.Git.Run as Git
import Bit.Utils (atomicWriteFileStr, toPosix)
import Data.List (foldl', isPrefixOf, isInfixOf)
import System.Environment (lookupEnv)
import Control.Monad (when, forM_, void)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Control.Exception (catch, IOException)

-- ============================================================================
-- Flow 1: Working Directory → Index (bit add <path>)
-- ============================================================================

-- | Make the git and bit subrepos among the @bit add@ path args visible to the
-- parent's index. Called after scanAndWrite and before Bit.add.
--
-- The child's git directory is never moved: the index copy of the child gets a
-- gitlink file pointing at it, which is all @git add@ needs to record a 160000
-- entry, now and after later commits in the child.
registerSubrepos :: FilePath -> FilePath -> FilePath -> [String] -> IO ()
registerSubrepos cwd bitDir prefix args =
    forM_ (filter (not . ("-" `isPrefixOf`)) args) $ \arg ->
        case relativeToRoot arg of
            Nothing  -> pure ()
            Just rel -> do
                hasGit <- Dir.doesPathExist (cwd </> rel </> ".git")
                hasBit <- Dir.doesDirectoryExist (cwd </> rel </> ".bit")
                -- A bit subrepo's git directory lives in its .bit/index
                registerSubrepo cwd (bitDir </> "index") $
                    if hasBit && not hasGit then rel </> ".bit" </> "index" else rel
  where
    -- Path of an arg relative to the repo root; Nothing for the root itself
    -- (the current repo, not a subrepo) and for paths outside it.
    relativeToRoot arg =
        case collapseDots (makeRelative cwd (cwd </> prefix </> arg)) of
            rel | rel == "." || isAbsolute rel || ".." `elem` splitDirectories rel -> Nothing
                | otherwise -> Just rel

-- | Point @<indexRoot>/<rel>/.git@ at the git directory of @<cwd>/<rel>@.
-- Does nothing if there is no git directory there.
registerSubrepo :: FilePath -> FilePath -> FilePath -> IO ()
registerSubrepo cwd indexRoot rel = do
    let workDir  = cwd </> rel
        indexDir = indexRoot </> rel
        indexGit = indexDir </> ".git"
    -- bit up to v0.1.3 moved the child's git directory into the parent's index
    -- and left the child without one. Give it back.
    stranded <- Dir.doesDirectoryExist indexGit
    workExists <- Dir.doesDirectoryExist workDir
    workHasGit <- Dir.doesPathExist (workDir </> ".git")
    when (stranded && workExists && not workHasGit) $ do
        Dir.renameDirectory indexGit (workDir </> ".git")
        hPutStrLn stderr $ "Restored the git history of subrepo '" ++ toPosix rel ++ "'."
    mWorkGit <- resolveGitDir workDir
    mIndexGit <- resolveGitDir indexDir
    case (mWorkGit, mIndexGit) of
        (Just workGit, Nothing) -> do
            Dir.createDirectoryIfMissing True indexDir
            from <- Dir.makeAbsolute indexDir
            to <- Dir.makeAbsolute workGit
            atomicWriteFileStr indexGit ("gitdir: " ++ toPosix (relativePath from to) ++ "\n")
            -- The index copy holds no files, so git would always call the child
            -- modified. Report only new commits in it.
            void $ Git.runGitAt indexRoot ["config", "diff.ignoreSubmodules", "dirty"]
        _ -> pure ()

-- | The git directory of a repo: its @.git@ directory, or the existing directory
-- its @.git@ gitlink file points to.
resolveGitDir :: FilePath -> IO (Maybe FilePath)
resolveGitDir dir = do
    let dotGit = dir </> ".git"
    isDir <- Dir.doesDirectoryExist dotGit
    isFile <- Dir.doesFileExist dotGit
    if isDir
        then pure (Just dotGit)
        else if not isFile
            then pure Nothing
            else do
                mTarget <- fmap (dir </>) <$> readGitlinkContent dotGit
                exists <- maybe (pure False) Dir.doesDirectoryExist mTarget
                pure (if exists then mTarget else Nothing)

-- | Resolve @.@ and @..@ components textually.
collapseDots :: FilePath -> FilePath
collapseDots = join' . reverse . foldl' step [] . splitDirectories . normalise
  where
    step acc "."  = acc
    step (c:cs) ".." | c /= ".." = cs
    step acc c    = c : acc
    join' [] = "."
    join' cs = joinPath cs

-- | Path from one absolute directory to another absolute path. Falls back to the
-- absolute target when they share no root (different Windows drives).
relativePath :: FilePath -> FilePath -> FilePath
relativePath from to = go (parts from) (parts to)
  where
    parts = splitDirectories . collapseDots
    go (a:as) (b:bs) | a == b = goShared as bs
    go _ _ = to
    goShared (a:as) (b:bs) | a == b = goShared as bs
    goShared as bs = joinPath (map (const "..") as ++ bs)

-- ============================================================================
-- Flow 2: Index → Working Directory (bit submodule commands)
-- ============================================================================

-- | Handle `bit submodule <args>` command.
-- Routes to git -C .bit/index submodule <args> and for mutating subcommands,
-- calls syncSubmoduleToWorkingDirectory to destructively replace the
-- working directory copy.
-- Passes -c protocol.file.allow=always so local file:// clones work
-- with modern git versions that block file transport by default.
submodule :: FilePath -> FilePath -> [String] -> IO ExitCode
submodule cwd bitDir args = do
    let indexPath = bitDir </> "index"
    code <- Git.runGitRawAt indexPath
        ("-c" : "protocol.file.allow=always" : "submodule" : args)
    -- After mutating subcommands, destructively replace working directory.
    -- Skip in junction mode — git operates on .bit/index/ directly via the
    -- junction, so there's no separate working directory to sync.
    junction <- lookupEnv "BIT_GIT_JUNCTION"
    when (code == ExitSuccess && isMutatingSubcommand args && junction /= Just "1") $
        syncSubmoduleToWorkingDirectory cwd bitDir
    pure code
  where
    isMutatingSubcommand ("add":_) = True
    isMutatingSubcommand ("update":_) = True
    isMutatingSubcommand ("deinit":_) = True
    isMutatingSubcommand ("foreach":_) = True
    isMutatingSubcommand _ = False

-- | Destructively replace working directory submodule content from .bit/index/.
-- For each submodule path in .gitmodules:
-- 1. Delete <submodule-path>/ in the working directory entirely
-- 2. Replace it with the contents of .bit/index/<submodule-path>/
-- 3. Copy the gitlink file with the path rewrite applied
--
-- The index copy is the source of truth; the working directory is overwritten.
syncSubmoduleToWorkingDirectory :: FilePath -> FilePath -> IO ()
syncSubmoduleToWorkingDirectory cwd bitDir = do
    let gitmodulesPath = bitDir </> "index" </> ".gitmodules"
    subPaths <- parseGitmodulesSubmodulePaths gitmodulesPath
    forM_ subPaths $ \subPath -> do
        let indexDir = bitDir </> "index" </> subPath
        let workDir = cwd </> subPath
        indexExists <- Dir.doesDirectoryExist indexDir
        when indexExists $ do
            -- Step 1: Delete working directory copy entirely
            workExists <- Dir.doesDirectoryExist workDir
            when workExists $
                Dir.removeDirectoryRecursive workDir
                    `catch` \(_ :: IOException) -> pure ()
            -- Step 2: Replace with contents from index (excluding .git)
            Dir.createDirectoryIfMissing True workDir
            syncDirExcludingGit indexDir workDir
            -- Step 3: Copy gitlink with path rewrite
            let indexGitlink = indexDir </> ".git"
            gitlinkExists <- Dir.doesFileExist indexGitlink
            when gitlinkExists $ do
                content <- readGitlinkContent indexGitlink
                case content of
                    Just gitdirLine -> do
                        let rewritten = rewriteGitlinkPath gitdirLine
                        BS.writeFile (workDir </> ".git")
                            (encodeUtf8 (T.pack ("gitdir: " ++ rewritten ++ "\n")))
                    Nothing ->
                        Dir.copyFileWithMetadata indexGitlink (workDir </> ".git")

-- ============================================================================
-- Shared helpers
-- ============================================================================

-- | Read a gitlink file and extract the gitdir path (without the "gitdir: " prefix).
readGitlinkContent :: FilePath -> IO (Maybe String)
readGitlinkContent path = do
    bs <- BS.readFile path
    case decodeUtf8' bs of
        Left _ -> pure Nothing
        Right t ->
            let firstLine = takeWhile (\c -> c /= '\n' && c /= '\r') (T.unpack t)
            in case stripPrefixStr "gitdir: " firstLine of
                Just rest -> pure (Just rest)
                Nothing -> pure Nothing
  where
    stripPrefixStr [] ys = Just ys
    stripPrefixStr (x:xs) (y:ys) | x == y = stripPrefixStr xs ys
    stripPrefixStr _ _ = Nothing

-- | Rewrite a gitlink gitdir path for use in the working directory.
-- Inside .bit/index/, the path resolves correctly (e.g., "../../.git/modules/a/sub").
-- In the working directory, we need to insert ".bit/index/" so the path routes
-- through .bit/index/ to reach the git modules directory.
--
-- Rule: find ".git/modules/" in the path and replace with ".bit/index/.git/modules/"
rewriteGitlinkPath :: String -> String
rewriteGitlinkPath path
    | ".git/modules/" `isInfixOf` path = insertBitIndex path
    | otherwise = path
  where
    insertBitIndex [] = []
    insertBitIndex s@(c:cs)
        | ".git/modules/" `isPrefixOf` s = ".bit/index/.git/modules/" ++ drop (length (".git/modules/" :: String)) s
        | otherwise = c : insertBitIndex cs

-- | Parse .gitmodules file and extract submodule paths.
-- Handles git's INI format where path lines are tab-indented:
--   [submodule "mymod"]
--       path = mymod
--       url = /some/path
parseGitmodulesSubmodulePaths :: FilePath -> IO [FilePath]
parseGitmodulesSubmodulePaths gitmodulesPath = do
    exists <- Dir.doesFileExist gitmodulesPath
    if not exists
        then pure []
        else do
            bs <- BS.readFile gitmodulesPath
            case decodeUtf8' bs of
                Left _ -> pure []
                Right t ->
                    let ls = lines (T.unpack t)
                        paths = [trim (drop (length ("path = " :: String)) trimmed)
                                | l <- ls
                                , let trimmed = trim l
                                , "path = " `isPrefixOf` trimmed
                                ]
                    in pure paths
  where
    trim = dropWhile isWhitespace . reverse . dropWhile isWhitespace . reverse
    isWhitespace c = c == ' ' || c == '\t' || c == '\r' || c == '\n'

-- | Recursively copy directory contents, excluding .git entries.
syncDirExcludingGit :: FilePath -> FilePath -> IO ()
syncDirExcludingGit src dst = do
    Dir.createDirectoryIfMissing True dst
    entries <- Dir.listDirectory src
    forM_ entries $ \name -> do
        when (name /= ".git") $ do
            let srcPath = src </> name
            let dstPath = dst </> name
            isDir <- Dir.doesDirectoryExist srcPath
            if isDir
                then syncDirExcludingGit srcPath dstPath
                else Dir.copyFileWithMetadata srcPath dstPath
