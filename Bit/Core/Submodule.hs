module Bit.Core.Submodule
  ( registerSubrepos
  , submodule
  ) where

import System.FilePath ((</>), isAbsolute, joinPath, makeRelative, normalise, splitDirectories)
import System.IO (hPutStrLn, stderr)
import System.Exit (ExitCode(..))
import qualified System.Directory as Dir
import qualified Bit.Git.Run as Git
import Bit.Utils (atomicWriteFileStr, toPosix)
import Data.List (foldl', isPrefixOf)
import System.Environment (lookupEnv)
import Control.Monad (when, unless, forM_, void)
import Data.Foldable (traverse_)
import Data.Maybe (isJust)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8')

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
        _ -> pure ()
    -- The index copy of a child holds no files, so git could always call the
    -- child modified. Report only new commits in it.
    when (isJust mWorkGit) $
        void $ Git.runGitAt indexRoot ["config", "diff.ignoreSubmodules", "dirty"]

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
-- Flow 2: bit submodule commands
-- ============================================================================

-- | Handle `bit submodule <args>` command.
--
-- Runs git submodule on the parent's index repo with the user's directory as the
-- work tree, so git itself clones, updates and clears the children where the
-- user works on them. Afterwards the index gets the new .gitmodules and a gitlink
-- to each child, as for @bit add <child>@.
--
-- Passes -c protocol.file.allow=always so local file:// clones work
-- with modern git versions that block file transport by default.
submodule :: FilePath -> FilePath -> FilePath -> [String] -> IO ExitCode
submodule cwd bitDir prefix args = do
    root <- Dir.makeAbsolute cwd
    indexRoot <- Dir.makeAbsolute (bitDir </> "index")
    let allowFile = ["-c", "protocol.file.allow=always"]
        inWorkTree = ["--git-dir=" ++ (indexRoot </> ".git"), "--work-tree=" ++ root]
    junction <- lookupEnv "BIT_GIT_JUNCTION"
    case junction of
        -- .bit/index is the working directory's own repo: nothing to redirect
        Just "1" -> Git.runGitRawAt indexRoot (allowFile ++ "submodule" : args)
        _ -> do
            repairSubmodules root indexRoot inWorkTree
            code <- Git.runGitRawAt (root </> prefix)
                (allowFile ++ inWorkTree ++ "submodule" : args)
            -- Also after a failure: git may have handled some of the children
            linkSubmodules root indexRoot
            pure code

-- | Undo what bit up to v0.1.4 left behind: it did not write .gitmodules to the
-- working directory, so the next scan deleted it, and it left core.worktree
-- pointing at the index copy of the child, so the child did not see its own files.
repairSubmodules :: FilePath -> FilePath -> [String] -> IO ()
repairSubmodules root indexRoot inWorkTree = do
    hasGitmodules <- Dir.doesFileExist (root </> ".gitmodules")
    -- Fails harmlessly when .gitmodules is not tracked
    unless hasGitmodules $ void $
        Git.runGitAt root (inWorkTree ++ ["checkout-index", "--", ".gitmodules"])
    subPaths <- parseGitmodulesSubmodulePaths (root </> ".gitmodules")
    forM_ subPaths $ \subPath -> do
        let workDir = root </> subPath
        mGitDir <- fmap collapseDots <$> resolveGitDir workDir
        case mGitDir of
            Just gitDir | isUnder (indexRoot </> ".git" </> "modules") gitDir ->
                void $ Git.runGitAt root
                    [ "config", "--file", gitDir </> "config"
                    , "core.worktree", toPosix (relativePath gitDir workDir) ]
            _ -> pure ()
  where
    isUnder dir path = splitDirectories (collapseDots dir) `isPrefixOf` splitDirectories path

-- | Bring .bit/index up to date with .gitmodules and the children it lists.
linkSubmodules :: FilePath -> FilePath -> IO ()
linkSubmodules root indexRoot = do
    let gitmodules = root </> ".gitmodules"
    exists <- Dir.doesFileExist gitmodules
    when exists $ do
        Dir.copyFileWithMetadata gitmodules (indexRoot </> ".gitmodules")
        parseGitmodulesSubmodulePaths gitmodules >>= traverse_ (registerSubrepo root indexRoot)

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
