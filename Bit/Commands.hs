{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Bit.Commands (run) where

import qualified Bit.Core as Bit
import Bit.Types (BitEnv(..), ForceMode(..), runBitM)
import Bit.Core.Helpers (getLocalHeadE)
import Control.Monad.IO.Class (liftIO)
import qualified Bit.Scan.Local as Scan  -- Only for the pre-scan in runCommand
import qualified Bit.Core.Submodule as Submodule
import Bit.Remote (getDefaultRemote, getUpstreamRemote, remoteSsh, resolveRemote)
import Bit.Core.Receive (receivePush)
import Bit.Ssh.Protocol (receiveCommand)
import qualified Bit.Device.Identity as Device
import Bit.IO.Concurrency (Concurrency(..))
import qualified Bit.Device.RemoteWorkspace as RemoteWorkspace
import System.Environment (getArgs, lookupEnv, setEnv)
import Bit.Help (printMainHelp, printTerseHelp, printCommandHelp)
import System.Exit (ExitCode(..), exitWith, exitSuccess)
import System.FilePath ((</>), makeRelative, takeDirectory)
import System.IO (hPutStrLn, stderr)
import Control.Monad (when, unless, void)
import qualified System.Directory as Dir
import qualified Bit.Git.Run as Git
import Data.List (dropWhileEnd, intercalate, isPrefixOf, stripPrefix)
import Data.Maybe (isJust)
import qualified System.Info
-- Strict IO imports to avoid Windows file locking issues
import qualified Data.ByteString as BS
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8')

run :: IO ()
run = do
    args <- getArgs
    -- When GIT_DIR is set, the user is explicitly controlling git's repo
    -- location. Pass through to git directly without .bit interception.
    -- This handles GIT_DIR=/dev/null (test_cmp), GIT_DIR=<path> (git test
    -- suite tests 10/13), and any other explicit GIT_DIR usage.
    mGitDir <- lookupEnv "GIT_DIR"
    case mGitDir of
        Just d | not (null d) -> Git.runGitGlobal args >>= exitWith
        _ -> pure ()
    -- In junction mode, pass through bit-only commands called with just
    -- -h/--help (e.g. `git init -h` → exit 129). Non-bit-only commands
    -- are handled by the junction early-exit in runCommand.
    mJunction <- lookupEnv "BIT_GIT_JUNCTION"
    when (mJunction == Just "1" && isBitOnlyHelpRequest args) $
        Git.runGitHere (filter (/= "--sequential") args) >>= exitWith
    -- When --git-dir or --work-tree appears as a leading global flag,
    -- pass through to git directly (same logic as GIT_DIR env var).
    when (hasExplicitGitDir args) $
        Git.runGitGlobal args >>= exitWith
    case args of
        []               -> Git.runGitGlobal [] >>= exitWith
        ["help"]         -> printMainHelp >> exitSuccess
        ["help", cmd]    -> printCommandHelp cmd >> exitSuccess
        ["help", c1, c2] -> printCommandHelp (c1 ++ " " ++ c2) >> exitSuccess
        ("help":flags)   | any ("--" `isPrefixOf`) flags -> Git.runGitGlobal args >>= exitWith
        ["-h"]           -> printMainHelp >> exitSuccess
        ["--help"]       -> printMainHelp >> exitSuccess
        _ | isGitGlobalFlag args -> Git.runGitGlobal args >>= exitWith
        ("-C":dir:rest) -> handleDashC dir rest
        -- Internal: the other computer's side of an SSH remote
        (name:rest) | name == receiveCommand -> receivePush rest
        _  -> case extractRemoteTarget args of
            RemoteError msg -> do
                hPutStrLn stderr $ "fatal: " ++ msg
                exitWith (ExitFailure 1)
            NoRemote remaining -> runCommand remaining
            RemoteFound remoteName remaining ->
                runRemoteCommand remoteName remaining

-- | Parse 'bit init [flags] [dir]' into InitOptions + target directory.
-- Flags that take a separate arg: --template, --separate-git-dir, --object-format,
-- --ref-format, -b, --initial-branch. All others are standalone.
parseInitArgs :: [String] -> (Bit.InitOptions, Maybe FilePath)
parseInitArgs = go Bit.defaultInitOptions Nothing
  where
    consumesNext f = f `elem`
        ["--template", "--object-format", "--ref-format"
        , "-b", "--initial-branch"]
    go opts dir [] = (opts, dir)
    go opts dir ("-q":rest) = go opts { Bit.initQuiet = True } dir rest
    go opts dir ("--quiet":rest) = go opts { Bit.initQuiet = True } dir rest
    -- Handle combined short flags: -qb VAL → -q -b VAL
    go opts dir (f:rest)
        | Just suffix <- stripPrefix "-q" f, not (null suffix), head suffix /= '-'
        = go opts { Bit.initQuiet = True } dir (('-':suffix) : rest)
    go opts dir ("--bare":rest) = go opts { Bit.initBare = True, Bit.initGitFlags = Bit.initGitFlags opts ++ ["--bare"] } dir rest
    go opts dir ("--separate-git-dir":v:rest) = go opts { Bit.initSeparateGitDir = Just v } dir rest
    go opts dir (f:rest)
        | Just v <- stripPrefix "--separate-git-dir=" f = go opts { Bit.initSeparateGitDir = Just v } dir rest
    go opts dir (f:v:rest)
        | consumesNext f = go opts { Bit.initGitFlags = Bit.initGitFlags opts ++ [f, v] } dir rest
    go opts dir (f:rest)
        | "-" `isPrefixOf` f = go opts { Bit.initGitFlags = Bit.initGitFlags opts ++ [f] } dir rest
        | otherwise = go opts (Just f) rest

-- | Peel git "global" flags that appear before the subcommand.
-- Currently handles @-c key=val@ and @--bare@.
peelGitGlobalFlags :: [String] -> ([String], [String])
peelGitGlobalFlags ("-c":val:rest) =
    let (more, remaining) = peelGitGlobalFlags rest
    in ("-c" : val : more, remaining)
peelGitGlobalFlags ("--bare":rest) =
    let (more, remaining) = peelGitGlobalFlags rest
    in ("--bare" : more, remaining)
peelGitGlobalFlags args = ([], args)

-- | Split peeled flags into @-c key=val@ pairs vs other flags (like @--bare@).
partitionDashC :: [String] -> ([String], [String])
partitionDashC ("-c":v:rest) = let (cs, os) = partitionDashC rest in ("-c":v:cs, os)
partitionDashC (x:rest) = let (cs, os) = partitionDashC rest in (cs, x:os)
partitionDashC [] = ([], [])

-- | Run 'bit init' with parsed options.
-- Bare repos are passed through to git directly (bit doesn't manage bare repos).
-- dashCFlags are @-c key=val@ pairs peeled from before "init".
runInit :: [String] -> [String] -> IO ()
runInit dashCFlags args = do
    let (opts, mDir) = parseInitArgs args
    let optsWithGlobal = opts { Bit.initGitGlobalFlags = dashCFlags }
    if Bit.initBare optsWithGlobal
        then do
            code <- Git.runGitGlobal (dashCFlags ++ "init" : args)
            when (code == ExitSuccess) $ do
                let bareDir = maybe "." id mDir
                Dir.createDirectoryIfMissing True (bareDir </> "bit" </> "cas")
            exitWith code
        else do
            targetDir <- case mDir of
                Nothing -> Dir.getCurrentDirectory
                Just d  -> Dir.makeAbsolute d
            unless (Bit.initQuiet optsWithGlobal) $
                putStrLn $ "Initializing bit in: " ++ targetDir
            code <- Bit.initializeRepoAt targetDir optsWithGlobal
            when (code == ExitSuccess) $
                unless (Bit.initQuiet optsWithGlobal) $
                    putStrLn "bit initialized successfully!"
            exitWith code

-- | Run 'bit import [dir]' — convert a git repo to a bit repo.
runImport :: [String] -> IO ()
runImport args = do
    targetDir <- case args of
        []    -> Dir.getCurrentDirectory
        [d]   -> Dir.makeAbsolute d
        _     -> do
            hPutStrLn stderr "usage: bit import [<directory>]"
            exitWith (ExitFailure 1)
    code <- Bit.importRepo targetDir
    exitWith code

-- | Run 'bit export [path]' — convert a bit repo back to a git repo.
-- Without a path: in-place export (removes .bit, restores .git).
-- With a path: copies to a new directory as a plain git repo.
runExport :: [String] -> IO ()
runExport args = do
    cwd <- Dir.getCurrentDirectory
    case args of
        [] -> do
            -- In-place: must be in a bit repo
            hasBit <- Dir.doesDirectoryExist (cwd </> ".bit")
            hasBitLink <- Dir.doesFileExist (cwd </> ".bit")
            if not hasBit && not hasBitLink
                then do
                    hPutStrLn stderr "fatal: not a bit repository (or any of the parent directories): .bit"
                    exitWith (ExitFailure 1)
                else do
                    code <- Bit.exportRepo Nothing cwd
                    exitWith code
        [p] -> do
            -- Export to path: find bit root from cwd
            hasBit <- Dir.doesDirectoryExist (cwd </> ".bit")
            hasBitLink <- Dir.doesFileExist (cwd </> ".bit")
            if not hasBit && not hasBitLink
                then do
                    hPutStrLn stderr "fatal: not a bit repository (or any of the parent directories): .bit"
                    exitWith (ExitFailure 1)
                else do
                    absTarget <- Dir.makeAbsolute p
                    code <- Bit.exportRepo (Just absTarget) cwd
                    exitWith code
        _ -> do
            hPutStrLn stderr "usage: bit export [<path>]"
            exitWith (ExitFailure 1)

-- | Git flags that don't need a repo (or .bit directory).
isGitGlobalFlag :: [String] -> Bool
isGitGlobalFlag (flag:_) = flag `elem`
    ["--exec-path", "--version", "--html-path", "--man-path", "--info-path"]
isGitGlobalFlag _ = False

-- | Check if --git-dir or --work-tree appears as a leading global flag.
-- Scans only flags before the first subcommand (non-flag argument), skipping
-- -c key=val and -C dir pairs. This avoids false positives on e.g.
-- "git rev-parse --git-dir" where --git-dir appears after the subcommand.
hasExplicitGitDir :: [String] -> Bool
hasExplicitGitDir = go
  where
    go [] = False
    go (x:rest)
        | "--git-dir=" `isPrefixOf` x   = True
        | "--work-tree=" `isPrefixOf` x  = True
        | x == "--git-dir"  = not (null rest)
        | x == "--work-tree" = not (null rest)
        | x == "-c" = go (drop 1 rest)
        | x == "-C" = go (drop 1 rest)
        | x == "--bare" = go rest
        | "-" `isPrefixOf` x = go rest
        | otherwise = False  -- reached subcommand, stop scanning

-- | Handle @git -C \<dir\> ...@ passthrough.
-- If the target directory contains a .bit/ repo, redirect into its index;
-- otherwise pass through to git unchanged.
handleDashC :: FilePath -> [String] -> IO ()
handleDashC dir rest = do
    hasBitDir <- Dir.doesDirectoryExist (dir </> ".bit")
    hasBitLink <- Dir.doesFileExist (dir </> ".bit")
    if hasBitDir || hasBitLink
        then do
            -- cd to the target directory and run through normal bit dispatch.
            -- This handles init (with correct relative path resolution),
            -- working tree commands (add/commit via scan), and passthrough
            -- (which uses the .git gitlink for native repo discovery).
            absDir <- Dir.makeAbsolute dir
            Dir.setCurrentDirectory absDir
            runCommand rest
        else do
            code <- Git.runGitRawAt dir rest
            -- In junction mode, after re-init of a plain git repo (e.g. linked
            -- worktree), re-add .bit to info/exclude. git recreates info/exclude
            -- from template during re-init, losing the .bit entry we added.
            mJunc <- lookupEnv "BIT_GIT_JUNCTION"
            when (mJunc == Just "1" && code == ExitSuccess
                  && not (null rest) && head rest == "init") $ do
                (_, commonDir, _) <- Git.spawnGit
                    ["-C", dir, "rev-parse", "--git-common-dir"]
                let gitCommon = filter (\c -> c /= '\n' && c /= '\r') commonDir
                let excludeFile = gitCommon </> "info" </> "exclude"
                exExists <- Dir.doesFileExist excludeFile
                when exExists $ do
                    content <- readFile excludeFile
                    unless (any (== ".bit") (lines content)) $
                        appendFile excludeFile "\n.bit\n"
            exitWith code

-- | Commands that must go through bit even in junction mode.
-- Used to bypass the junction early-exit so these still go through bit.
-- "init" is here deliberately: even in junction mode, `git init` must create
-- a .bit repo. The hybrid .git architecture (see createGitJunction) ensures
-- .git is a real directory at repo root, so tests that do `mkdir .git/hooks`
-- or `cp -r .git/modules` work correctly. .bit/index/.git is a gitfile
-- pointing back to ../../.git, so `git -C .bit/index` still finds the repo.
isBitOnlyCommand :: [String] -> Bool
isBitOnlyCommand args =
    let stripped = filter (`notElem` ["-h", "--help", "--sequential"]) args
        -- Peel global flags like -c key=val that appear before the command
        (_, coreArgs) = peelGitGlobalFlags stripped
    in commandKey coreArgs `elem` bitOnlyCommands
  where
    bitOnlyCommands = ["init", "export", "import", "become-git", "become-bit"]

-- | True when args represent a bit-only command called with just -h/--help.
-- In junction mode, `git init -h` should display git's usage (exit 129),
-- not run bit's init handler. This detects that pattern.
isBitOnlyHelpRequest :: [String] -> Bool
isBitOnlyHelpRequest args =
    isBitOnlyCommand args && hasOnlyHelp
  where
    hasOnlyHelp =
        let (_, coreArgs) = peelGitGlobalFlags args
        in case coreArgs of
            (_cmd : rest) -> all (`elem` ["-h", "--help"]) rest && not (null rest)
            _             -> False

-- | Commands that bit handles natively (not aliases).
-- Checks the first word of the command key, so multi-word commands like
-- "remote add" or "merge --continue" are recognized via their root command.
isKnownCommand :: String -> Bool
isKnownCommand name = root `elem` knownRoots
  where
    root = takeWhile (/= ' ') name
    knownRoots =
        [ "init", "import", "export", "add", "commit", "diff", "status", "log", "ls-files"
        , "rm", "mv", "reset", "restore", "checkout", "revert", "branch", "merge"
        , "push", "pull", "fetch", "remote", "verify", "repair", "hydrate", "fsck"
        , "cas", "submodule"
        , "lock", "unlock", "locks"
        , "help", "become-git", "become-bit"
        ]

-- | Try to expand a git alias and re-dispatch, or pass through to git.
-- When a .bit/index path is available, queries local+global config;
-- otherwise queries global config only.
-- If no alias is found, passes the command through to git directly.
-- Tracks alias depth via BIT_ALIAS_DEPTH env var to detect loops (max 10).
tryAlias :: Maybe FilePath -> FilePath -> FilePath -> String -> [String] -> IO ()
tryAlias mIndexPath origCwd root name rest = do
    -- Check alias depth to detect loops
    depthStr <- lookupEnv "BIT_ALIAS_DEPTH"
    let depth = maybe 0 (\s -> case reads s of { [(n,"")] -> n; _ -> 0 }) depthStr :: Int
    when (depth >= 10) $ do
        hPutStrLn stderr $ "fatal: alias loop detected: expansion of '" ++ name ++ "' does not terminate"
        exitWith (ExitFailure 128)
    let gitArgs = case mIndexPath of
            Just p  -> ["-C", p, "config", "--get", "alias." ++ name]
            Nothing -> ["config", "--get", "alias." ++ name]
    (code, out, _) <- Git.spawnGit gitArgs
    case code of
        ExitSuccess ->
            let expanded = words (filter (/= '\r') (filter (/= '\n') out))
            in case expanded of
                -- Shell aliases must run from CWD (not .bit/index) because git
                -- resolves paths relative to the working tree root. Using -C .bit/index
                -- would make the working tree root be .bit/index, breaking relative paths.
                (x:_) | "!" `isPrefixOf` x -> Git.runGitGlobal (name : rest) >>= exitWith
                [] -> passthrough (name : rest)
                _ -> do
                    setEnv "BIT_ALIAS_DEPTH" (show (depth + 1))
                    runCommand (expanded ++ rest) >> exitSuccess
        _ -> passthrough (name : rest)
  where
    passthrough args = case mIndexPath of
        Just p  -> do
            -- cd to repo root so .git (junction or gitlink) is found at CWD.
            -- CWD may still be origCwd (user's subdirectory) at this point.
            Dir.setCurrentDirectory root
            hasGitDir <- Dir.doesDirectoryExist ".git"
            hasGitFile <- Dir.doesFileExist ".git"
            -- NOTE: No IO calls between the doesDirectoryExist/doesFileExist
            -- checks above and the if/else below. On Windows, calling
            -- getCurrentDirectory (or any file IO) before the hasGitDir check
            -- causes subtle side effects on junction resolution that break
            -- subsequent git operations. The CWD restore must happen INSIDE
            -- each branch.
            if hasGitDir
                then do
                    -- Restore user's CWD so relative paths in args resolve correctly.
                    -- When CWD changes, also pass --work-tree=<root> because git
                    -- follows the .git junction to .bit/index/.git and thinks the
                    -- work tree is .bit/index/, making relative paths like ../f fail.
                    when (root /= origCwd) $ do
                        Dir.setCurrentDirectory origCwd
                    Git.runGitGlobal
                        (if root /= origCwd
                            then "--work-tree" : root : args
                            else args)
                        >>= exitWith
                else if hasGitFile
                    then do
                        -- Read gitlink target BEFORE restoring CWD (gitlink is at repo root)
                        mTarget <- readGitlink ".git"
                        -- Now restore CWD for relative path resolution
                        when (root /= origCwd) $
                            Dir.setCurrentDirectory origCwd
                        case mTarget of
                            Just target ->
                                -- Pass --work-tree=<root> alongside --git-dir so git
                                -- uses the repo root as worktree, not CWD. Without this,
                                -- relative paths like "../foo" resolve incorrectly when
                                -- running from a subdirectory.
                                Git.runGitGlobal
                                    ("--git-dir" : target : "--work-tree" : root : args)
                                    >>= exitWith
                            Nothing ->
                                Git.runGitGlobal args >>= exitWith
                    else Git.runGitRawAt p args >>= exitWith
        Nothing -> Git.runGitGlobal args >>= exitWith   -- no bit repo: bare git

-- | Result of extracting a remote target from CLI args.
data RemoteExtract
    = NoRemote [String]            -- ^ No remote specified; remaining args
    | RemoteFound String [String]  -- ^ Remote name + remaining args
    | RemoteError String           -- ^ Error message

-- | Extract @<remote> or --remote <name> from the leading args.
-- Both forms must appear at the start of the arg list, consistent with
-- each other and avoiding conflicts with subcommand flags (e.g. verify --remote).
extractRemoteTarget :: [String] -> RemoteExtract
extractRemoteTarget [] = NoRemote []
extractRemoteTarget (('@':name@(_:_)):rest)
    | "--remote" `elem` rest = RemoteError
        "Cannot use both @<remote> and --remote <name>."
    | otherwise = RemoteFound name rest
extractRemoteTarget ("--remote":name:rest) = RemoteFound name rest
extractRemoteTarget ["--remote"] = RemoteError
    "'--remote' requires a remote name argument."
extractRemoteTarget args = NoRemote args

-- | Parse the flags of @bit verify@ / @bit repair@ and run the action with
-- them, or print the problem and exit 1.
withVerifyFlags :: Bit.RepairMode -> [String] -> (Bit.HashMode -> Bit.RepairMode -> IO ()) -> IO ()
withVerifyFlags defaultRepair flags action =
    case parseVerifyFlags defaultRepair flags of
        Right (hashMode, repairMode) -> action hashMode repairMode
        Left msg -> do
            hPutStrLn stderr $ "error: " ++ msg
            exitWith (ExitFailure 1)

-- | @bit repair@ (default 'Bit.AutoRepair') takes only the hashing flags.
parseVerifyFlags :: Bit.RepairMode -> [String] -> Either String (Bit.HashMode, Bit.RepairMode)
parseVerifyFlags defaultRepair flags = do
    case filter (`notElem` allowed) flags of
        []    -> Right ()
        (f:_) -> Left $ "unknown option '" ++ f ++ "' (expected " ++ intercalate ", " allowed ++ ")"
    hashMode <- pick ("--full", Bit.HashFull) ("--size-only", Bit.HashSizeOnly) Bit.HashAsk
    repairMode <- pick ("--repair", Bit.AutoRepair) ("--no-repair", Bit.NoRepair) defaultRepair
    pure (hashMode, repairMode)
  where
    allowed = ["--full", "--size-only", "--sequential"] ++ case defaultRepair of
        Bit.AutoRepair -> []
        _              -> ["--repair", "--no-repair"]
    pick (flagA, a) (flagB, b) def = case (flagA `elem` flags, flagB `elem` flags) of
        (True, True)   -> Left $ "cannot use both " ++ flagA ++ " and " ++ flagB
        (True, False)  -> Right a
        (False, True)  -> Right b
        (False, False) -> Right def

-- | Execute a command in the context of an ephemeral remote workspace.
-- Each command fetches the bundle from remote, inflates into a temp workspace,
-- operates, re-bundles if needed, and pushes back. No persistent workspace.
runRemoteCommand :: String -> [String] -> IO ()
runRemoteCommand remoteName args = do
    origCwd <- Dir.getCurrentDirectory
    mRoot <- findBitRoot origCwd
    case mRoot of
        Just (NormalRoot _) -> pure ()
        _ -> do
            hPutStrLn stderr "fatal: not a bit repository (or any of the parent directories): .bit"
            exitWith (ExitFailure 1)
    let cwd = case mRoot of
            Just (NormalRoot r) -> r
            _                   -> origCwd
    Dir.setCurrentDirectory cwd
    -- Resolve bitDir and set index path for git commands
    remoteBitDir' <- resolveBitDir cwd
    Git.setIndexPath (remoteBitDir' </> "index")

    mRemote <- resolveRemote cwd remoteName
    case mRemote of
        Nothing -> do
            hPutStrLn stderr $ "fatal: remote '" ++ remoteName ++ "' not found."
            exitWith (ExitFailure 1)
        Just remote -> do
            let isSequential = "--sequential" `elem` args
                concurrency = if isSequential then Sequential else Parallel 0
                cmd = filter (/= "--sequential") args
                runVerifyCmd defaultRepair flags = withVerifyFlags defaultRepair flags $ \hashMode repairMode -> do
                    remoteBitDir <- resolveBitDir cwd
                    let env = BitEnv cwd remoteBitDir "" (Just remote) NoForce
                    runBitM env $ Bit.verify (Bit.VerifyRemotePath remote) hashMode repairMode concurrency
                rejectFilesystem = do
                    mType <- Device.readRemoteType cwd remoteName
                    let isFs = maybe False Device.isFilesystemType mType
                    when (isFs || isJust (remoteSsh remote)) $ do
                        hPutStrLn stderr "Remote workspaces are only supported for cloud remotes."
                        hPutStrLn stderr "For filesystem and SSH remotes, navigate to the directory and run bit commands there."
                        exitWith (ExitFailure 1)
                rejectMetadataOnly = do
                    layout <- Device.readRemoteLayout cwd remoteName
                    when (layout == Device.LayoutMetadata) $ do
                        hPutStrLn stderr "error: Remote workspace commands are not supported for metadata-only remotes."
                        hPutStrLn stderr "Metadata-only remotes sync history only, not file content."
                        exitWith (ExitFailure 1)
            case cmd of
                ["init"] ->
                    rejectFilesystem >> rejectMetadataOnly >> RemoteWorkspace.initRemote remote remoteName
                ("add":paths) ->
                    rejectFilesystem >> rejectMetadataOnly >> RemoteWorkspace.addRemote remote paths >>= exitWith
                ("commit":commitArgs) ->
                    rejectFilesystem >> rejectMetadataOnly >> RemoteWorkspace.commitRemote remote commitArgs >>= exitWith
                ("status":rest) ->
                    rejectFilesystem >> rejectMetadataOnly >> RemoteWorkspace.statusRemote remote rest >>= exitWith
                ("log":rest) ->
                    rejectFilesystem >> rejectMetadataOnly >> RemoteWorkspace.logRemote remote rest >>= exitWith
                ("ls-files":rest) ->
                    rejectFilesystem >> rejectMetadataOnly >> RemoteWorkspace.lsFilesRemote remote rest >>= exitWith
                ("verify":flags) ->
                    runVerifyCmd Bit.PromptRepair flags
                ("repair":flags) ->
                    runVerifyCmd Bit.AutoRepair flags
                _ -> do
                    hPutStrLn stderr $ "error: command not supported in remote context: " ++ unwords cmd
                    hPutStrLn stderr "Supported: init, add, commit, status, log, ls-files, verify, repair"
                    exitWith (ExitFailure 1)

-- | Helper function to push with upstream tracking
pushWithUpstream :: BitEnv -> FilePath -> Bit.PushOptions -> String -> IO ()
pushWithUpstream env cwd pushOpts name = do
    mNamedRemote <- resolveRemote cwd name
    let envWithRemote = env { envRemote = mNamedRemote }
    runBitM envWithRemote (Bit.push pushOpts)
    -- After successful push, set upstream tracking
    void $ Git.setupBranchTrackingFor name
    putStrLn $ "branch 'main' set up to track '" ++ name ++ "/main'."

-- | Resolve the .bit directory from a repo root.
-- For normal repos, .bit is a directory. For separated repos, .bit is a file
-- (bitlink) containing "bitdir: <path>" pointing to the real bit directory.
resolveBitDir :: FilePath -> IO FilePath
resolveBitDir root = do
    let dotBit = root </> ".bit"
    isDir <- Dir.doesDirectoryExist dotBit
    if isDir
        then pure dotBit
        else do
            isFile <- Dir.doesFileExist dotBit
            if isFile
                then do
                    bs <- BS.readFile dotBit
                    let content = either (const "") T.unpack (decodeUtf8' bs)
                    case lines content of
                        (firstLine:_) -> pure (drop 8 (filter (/= '\r') firstLine))
                        [] -> error "not a bit repository: empty .bit file"
                else error "not a bit repository"

-- | Read a gitlink file and extract the gitdir target path.
-- Returns Nothing if the file is not a valid gitlink (missing "gitdir: " prefix).
readGitlink :: FilePath -> IO (Maybe String)
readGitlink path = do
    raw <- BS.readFile path
    case decodeUtf8' raw of
        Left _ -> pure Nothing
        Right t ->
            let firstLine = takeWhile (\c -> c /= '\n' && c /= '\r')
                              (T.unpack t)
            in pure $ stripPrefix "gitdir: " firstLine

-- | Extract the command key from args for help lookup.
-- Handles multi-word commands like "remote add", "merge --continue", etc.
commandKey :: [String] -> String
commandKey ("remote":sub:_)
    | sub `elem` ["add", "show"] = "remote " ++ sub
commandKey ("merge":sub:_)
    | sub `elem` ["--continue", "--abort"] = "merge " ++ sub
commandKey ("branch":sub:_)
    | sub `elem` ["--unset-upstream"] = "branch " ++ sub
commandKey ("cas":sub:_)
    | sub `elem` ["backfill", "gc", "rehash"] = "cas " ++ sub
commandKey (cmd:_) = cmd
commandKey [] = ""

-- | Result of walking up to find a bit repository.
data BitRoot
    = NormalRoot FilePath   -- ^ Standard repo with .bit/ directory
    | BareRoot FilePath     -- ^ Git bare repo with bit/ subdirectory

-- | Walk up from the given directory to find the closest bit repository.
-- Checks for both .bit/ (normal repo) and bare repo markers (HEAD + bit/) at
-- each level, returning whichever is closest. This ensures a bare repo nested
-- inside a normal repo's tree is found before the parent normal repo.
-- Respects BIT_CEILING_DIRECTORIES to stop the walk.
findBitRoot :: FilePath -> IO (Maybe BitRoot)
findBitRoot start = do
    ceilings <- getCeilingDirs
    canonStart <- Dir.canonicalizePath start
    go ceilings canonStart
  where
    go ceilings dir = do
        hasDotBit <- Dir.doesDirectoryExist (dir </> ".bit")
        hasBitLink <- Dir.doesFileExist (dir </> ".bit")
        if hasDotBit || hasBitLink
            then pure (Just (NormalRoot dir))
            else do
                hasBitDir <- Dir.doesDirectoryExist (dir </> "bit")
                hasHead <- Dir.doesFileExist (dir </> "HEAD")
                if hasBitDir && hasHead
                    then pure (Just (BareRoot dir))
                    else let parent = takeDirectory dir
                         in if parent == dir || dir `elem` ceilings
                            then pure Nothing
                            else go ceilings parent
    getCeilingDirs = do
        mBit <- lookupEnv "BIT_CEILING_DIRECTORIES"
        mGit <- lookupEnv "GIT_CEILING_DIRECTORIES"
        let sep = if System.Info.os `elem` ["mingw32", "win32"] then ';' else ':'
            parse Nothing = []
            parse (Just val) = filter (not . null) (splitOn sep val)
            raw = parse mBit ++ parse mGit
        mapM Dir.canonicalizePath raw
    splitOn _ [] = []
    splitOn c s  = let (w, rest) = break (== c) s
                   in w : case rest of { [] -> []; (_:t) -> splitOn c t }

runCommand :: [String] -> IO ()
runCommand args = do
    -- In junction mode (BIT_GIT_JUNCTION=1), bit is just a transparent git
    -- wrapper. Pass most commands straight to git before any repo discovery,
    -- help interception, or flag parsing. This ensures git's exit codes
    -- (e.g. 129 for -h) are preserved exactly, and commands work even when
    -- the repo state is corrupt (e.g. invalid index for "merge -h").
    -- Only --sequential is bit-specific and should be removed.
    -- Exception: bit-only commands (export, import) that git doesn't have
    -- must still go through bit's command handling.
    junctionEarly <- lookupEnv "BIT_GIT_JUNCTION"
    when (junctionEarly == Just "1" && not (isBitOnlyCommand args)) $
        Git.runGitHere (filter (/= "--sequential") args) >>= exitWith

    let hasHelp = "--help" `elem` args
    let hasTerseHelp = "-h" `elem` args
    let hasForce = "--force" `elem` args || "-f" `elem` args
    let hasForceWithLease = "--force-with-lease" `elem` args
    let isSequential = "--sequential" `elem` args
    when (hasForce && hasForceWithLease) $ do
        hPutStrLn stderr "fatal: Cannot use both --force and --force-with-lease"
        exitWith (ExitFailure 1)
    let forceMode
          | hasForce          = Force
          | hasForceWithLease = ForceWithLease
          | otherwise         = NoForce
    let concurrency = if isSequential then Sequential else Parallel 0
    -- Note: -f is NOT stripped here because it means different things per command
    -- (e.g. -f = --file for config, -f = --force for checkout). The hasForce
    -- check above detects it for push/pull force mode; passthrough commands
    -- keep -f for git to interpret per-command.
    let cmdBase = filter (`notElem` ["--force", "--force-with-lease", "--sequential"]) args
    let cmdName0 = commandKey (filter (`notElem` ["-h", "--help"]) cmdBase)

    -- Help intercept (before repo check — help works without a repo)
    -- Only intercept for known bit commands; unknown commands pass through
    -- to git with -h/--help intact (git expects exit code 129 for -h).
    -- Junction mode already exited above, so this only runs in normal mode.
    when (hasHelp || hasTerseHelp) $
        if null cmdName0
            then printMainHelp >> exitSuccess
            else when (isKnownCommand cmdName0) $
                if hasTerseHelp
                    then printTerseHelp cmdName0 >> exitSuccess
                    else printCommandHelp cmdName0 >> exitSuccess

    -- Strip -h/--help for known commands (already handled above or will be
    -- handled by bit). For unknown commands, keep them for git passthrough.
    let cmd = if isKnownCommand cmdName0
                then filter (`notElem` ["-h", "--help"]) cmdBase
                else cmdBase

    -- init runs before repo discovery — it creates repos, not uses them.
    -- Peel global flags (-c key=val, --bare) that appear before "init".
    let (peeledFlags, coreCmd) = peelGitGlobalFlags cmd
    let (dashCFlags, otherPeeled) = partitionDashC peeledFlags
    case coreCmd of
        ("init":rest) -> runInit dashCFlags (otherPeeled ++ rest)
        ("import":rest) -> runImport rest
        ("export":rest) -> runExport rest
        ("become-git":flags) -> Bit.becomeGit flags >> exitSuccess
        ["become-bit"] -> Bit.becomeBit >> exitSuccess
        _ -> pure ()

    origCwd <- Dir.getCurrentDirectory

    -- If CWD is itself a git directory (bare repo, .git dir) but NOT a bit
    -- repo, pass through to git. This prevents bit from walking up to a
    -- parent .bit/ repo when the user (or test) cd'd into a git directory.
    hasHead <- Dir.doesFileExist (origCwd </> "HEAD")
    hasRefs <- Dir.doesDirectoryExist (origCwd </> "refs")
    hasDotBit <- Dir.doesDirectoryExist (origCwd </> ".bit")
    hasDotBitLink <- Dir.doesFileExist (origCwd </> ".bit")
    when (hasHead && hasRefs && not hasDotBit && not hasDotBitLink) $
        Git.runGitHere cmd >>= exitWith

    mRoot <- findBitRoot origCwd

    -- Handle bare repo case: pass through to git for unknown commands,
    -- reject known bit commands that require a work tree
    case mRoot of
        Just (BareRoot _) -> case cmd of
            (name:rest) | not (isKnownCommand name) -> tryAlias Nothing origCwd origCwd name rest
            _ -> do
                hPutStrLn stderr "fatal: this operation must be run in a work tree"
                exitWith (ExitFailure 128)
        _ -> pure ()

    let bitExists = case mRoot of { Just (NormalRoot _) -> True; _ -> False }
        root = case mRoot of
            Just (NormalRoot r) -> r
            _                   -> origCwd
        prefix = case mRoot of
            Just (NormalRoot r) -> let rel = makeRelative r origCwd
                                   in if rel == "." then "" else rel
            _                   -> ""

    -- Preliminary .bit/index for setIndexPath and tryAlias (relative; git -C uses it)
    bitDirPrelim <- if bitExists then resolveBitDir root else pure (root </> ".bit")
    let indexPath = bitDirPrelim </> "index"
    when bitExists $ Git.setIndexPath indexPath

    -- Bit-specific config: intercept known bit config keys before alias/passthrough.
    -- All other config forms (--global, --unset-all, -f, alias.*, etc.) fall through
    -- to the unknown-command path and reach git via passthrough.
    case cmd of
        ["config", "--list"] | bitExists -> do
            Dir.setCurrentDirectory root
            bd <- resolveBitDir =<< Dir.getCurrentDirectory
            Bit.configListWithRoot bd >> exitWith ExitSuccess
        ["config", key] | bitExists && key `elem` Bit.knownConfigKeys -> do
            Dir.setCurrentDirectory root
            bd <- resolveBitDir =<< Dir.getCurrentDirectory
            Bit.configGetWithRoot bd key >> exitWith ExitSuccess
        ["config", key, value] | bitExists && key `elem` Bit.knownConfigKeys -> do
            Dir.setCurrentDirectory root
            bd <- resolveBitDir =<< Dir.getCurrentDirectory
            Bit.configSetWithRoot bd key value >> exitWith ExitSuccess
        _ -> pure ()

    -- For unknown commands, try alias expansion before repo check.
    let mIndexPath = if bitExists then Just indexPath else Nothing
    case cmd of
        (name:rest) | not (isKnownCommand name) ->
            tryAlias mIndexPath origCwd root name rest
        _ -> pure ()

    -- Repo existence check (init and unknown commands already handled above)
    when (not bitExists) $ do
        hPutStrLn stderr "fatal: not a bit repository (or any of the parent directories): .bit"
        exitWith (ExitFailure 1)

    -- Change to repo root so .bit/ paths resolve correctly and bitDir can be absolute
    when bitExists $
        Dir.setCurrentDirectory root

    -- Re-resolve .bit so it is absolute (needed for CAS/metadata paths when root was relative)
    bitDir <- if bitExists then (resolveBitDir =<< Dir.getCurrentDirectory) else pure (root </> ".bit")
    when bitExists $ Git.setIndexPath (bitDir </> "index")

    -- Ensure index/<prefix> subdirectory exists for git -C
    when (bitExists && not (null prefix)) $
        Dir.createDirectoryIfMissing True (indexPath </> prefix)

    let cwd = root

    -- Lightweight env (no scan) — for fetch, verify, and explicit-remote commands (falls back to "origin")
    let baseEnv = do
            mRemote <- getDefaultRemote cwd
            pure $ BitEnv cwd bitDir prefix mRemote forceMode

    -- Strict upstream env — requires branch.main.remote (for push and pull without explicit remote)
    let upstreamEnv = do
            mRemote <- getUpstreamRemote cwd
            pure $ BitEnv cwd bitDir prefix mRemote forceMode

    -- Scan working tree → update metadata → remove orphans for deleted files.
    -- cleanOrphanMetadata ensures git sees file deletions (removes stale .bit/index/ files).
    -- Verify is unaffected: it reads committed metadata from git history, not the filesystem.
    let scanAndWrite = do
            localFiles <- Scan.scanWorkingDir cwd concurrency
            Scan.writeMetadataFiles cwd localFiles
            Scan.cleanOrphanMetadata cwd localFiles

    -- Helper functions for running commands
    let runScanned action = do { scanAndWrite; env <- baseEnv; runBitM env action }
    let runBase action = baseEnv >>= \env -> runBitM env action
    -- push/pull without explicit remote: use upstreamEnv (no "origin" fallback)
    let runUpstream action = upstreamEnv >>= \env -> runBitM env action
    let runScannedUpstream action = do { scanAndWrite; env <- upstreamEnv; runBitM env action }
    let runScannedWithRemote name action = do
            scanAndWrite
            env <- baseEnv
            mNamedRemote <- resolveRemote cwd name
            runBitM env { envRemote = mNamedRemote } action
    let runBaseWithRemote name action = do
            env <- baseEnv
            mNamedRemote <- resolveRemote cwd name
            runBitM env { envRemote = mNamedRemote } action
    let runPushWithUpstream pushOpts name = baseEnv >>= \env -> pushWithUpstream env cwd pushOpts name
    let isPush ("push":_) = True
        isPush _ = False

    case cmd of
        -- ── No env needed ────────────────────────────────────
        -- (init is dispatched earlier, before repo discovery)
        ("remote":"add":rest)           -> do
            let filtered = filter (`notElem` ["--bare", "--metadata-only"]) rest
                bare = "--bare" `elem` rest
                metaOnly = "--metadata-only" `elem` rest
            when (bare && metaOnly) $ do
                hPutStrLn stderr "error: --bare and --metadata-only are mutually exclusive."
                exitWith (ExitFailure 1)
            case filtered of
                [name, url] -> Bit.remoteAdd name url bare metaOnly
                _ -> do hPutStrLn stderr "usage: bit remote add <name> <url> [--bare|--metadata-only]"; exitWith (ExitFailure 1)
        ["fsck"]                        -> Bit.fsck cwd
        ["merge", "--abort"]            -> Bit.mergeAbort
        ["branch", "--unset-upstream"]  -> Bit.unsetUpstream
        -- config: bit-specific keys handled above; everything else passes through to git
        ("config":rest)                 -> Git.runGitRawAt (bitDir </> "index") ("config" : rest) >>= exitWith
        ["cas", "backfill"]             -> Bit.casBackfill cwd >> exitWith ExitSuccess
        ("cas":"gc":gcRest)             -> Bit.casGc ("--dry-run" `elem` gcRest) cwd >> exitWith ExitSuccess
        ["cas", "rehash"]               -> Bit.casRehash cwd >> exitWith ExitSuccess

        -- ── Binary-asset locks ───────────────────────────────
        ("lock":remoteN:lockPaths_)
            | not (null lockPaths_)     -> Bit.lockPaths cwd remoteN lockPaths_ >>= exitWith
        -- Note: --force is stripped from args globally (see hasForce above).
        ("unlock":remoteN:ps)
            | not (null ps)             -> Bit.unlockPaths cwd remoteN hasForce ps >>= exitWith
        ["locks", remoteN]              -> Bit.listLocks cwd remoteN >>= exitWith
        ("lock":_)                      -> do hPutStrLn stderr "usage: bit lock <remote> <path>..."; exitWith (ExitFailure 1)
        ("unlock":_)                    -> do hPutStrLn stderr "usage: bit unlock [--force] <remote> <path>..."; exitWith (ExitFailure 1)
        ("locks":_)                     -> do hPutStrLn stderr "usage: bit locks <remote>"; exitWith (ExitFailure 1)

        -- ── Lightweight env (no scan) ────────────────────────
        ("log":rest)                    -> Bit.log prefix rest >>= exitWith
        ("ls-files":rest)               -> Bit.lsFiles prefix rest >>= exitWith
        ["remote", "show"]              -> runBase $ Bit.remoteShow Nothing
        ["remote", "show", name]        -> runBaseWithRemote name $ Bit.remoteShow (Just name)
        ("verify":flags)                -> withVerifyFlags Bit.PromptRepair flags $ \hashMode repairMode ->
            runBase $ Bit.verify Bit.VerifyLocal hashMode repairMode concurrency
        ("repair":flags)                -> withVerifyFlags Bit.AutoRepair flags $ \hashMode repairMode ->
            runBase $ Bit.verify Bit.VerifyLocal hashMode repairMode concurrency
        ["hydrate", name]               -> runBaseWithRemote name $ Bit.hydrate concurrency
        ["hydrate"]                     -> do hPutStrLn stderr "usage: bit hydrate <remote>"; exitWith (ExitFailure 1)

        ("rm":rest)                     -> runBase (Bit.rm rest) >>= exitWith
        ("branch":rest)                 -> Bit.branch prefix rest >>= exitWith

        -- ── Full scanned env (needs working directory state) ─
        ("add":rest)                    -> do
            scanAndWrite
            Submodule.registerSubrepos cwd bitDir prefix rest
            Bit.add prefix rest >>= exitWith
        ("commit":rest)                 -> do
            scanAndWrite
            Bit.commit prefix rest >>= exitWith
        ("diff":rest)                   -> do
            scanAndWrite
            Bit.diff prefix rest >>= exitWith
        ("mv":rest)                     -> runBase (Bit.mv rest) >>= exitWith
        ("reset":rest)                  -> runBase (Bit.reset rest) >>= exitWith
        ["merge", "--continue"]         -> runScanned Bit.mergeContinue
        ("merge":rest)                  -> Bit.merge prefix rest >>= exitWith
        ("status":rest)                 -> runScanned (Bit.status rest) >>= exitWith
        ("restore":rest)                -> runBase (Bit.restore rest) >>= exitWith
        ("checkout":rest)               -> runBase (Bit.checkout rest) >>= exitWith
        ("revert":rest)                 -> runBase (Bit.revert rest) >>= exitWith
        
        -- push (no scan needed — uses git metadata diff; requires upstream)
        -- Filter -f, --metadata-only and --init from push args
        _ | isPush cmd -> do
            let filtered = filter (`notElem` ["-f", "--metadata-only", "--init"]) cmd
                pushOpts = Bit.PushOptions
                    { Bit.pushMetadataOnly = "--metadata-only" `elem` cmd
                    , Bit.pushEmptyRemote  = if "--init" `elem` cmd then Bit.InitializeAgain else Bit.StopIfUsedBefore
                    }
            case filtered of
                ["push"]                        -> runUpstream (Bit.push pushOpts)
                ["push", "-u", name]            -> runPushWithUpstream pushOpts name
                ["push", "--set-upstream", name] -> runPushWithUpstream pushOpts name
                ["push", name]                  -> runBaseWithRemote name (Bit.push pushOpts)
                _ -> Git.runGitRaw cmd >>= exitWith

        -- submodule (git submodule, with the user's directory as work tree)
        ("submodule":rest)              -> Submodule.submodule cwd bitDir prefix rest >>= exitWith

        -- fetch (falls back to "origin" like git fetch)
        ["fetch"]                       -> runScanned Bit.fetch
        ["fetch", name]                 -> runScannedWithRemote name Bit.fetch

        -- Catch-all for fetch with extra flags (e.g. fetch --all, fetch origin main)
        ("fetch":_)                     -> Git.runGitRawAt (bitDir </> "index") ("fetch" : filter (/= "-f") (drop 1 cmd)) >>= exitWith

        -- pull (no explicit remote: requires upstream, no "origin" fallback)
        ("pull":pullArgs) -> do
            let metaOnly = "--metadata-only" `elem` pullArgs
                filtered = filter (/= "--metadata-only") pullArgs
                defOpts = Bit.defaultPullOptions { Bit.pullMetadataOnly = metaOnly }
                arOpts  = Bit.PullOptions Bit.PullAcceptRemote metaOnly
                mmOpts  = Bit.PullOptions Bit.PullManualMerge metaOnly
            case filtered of
                []                          -> runScannedUpstream $ Bit.pull defOpts
                [name] | name `notElem` ["--accept-remote", "--manual-merge"]
                                            -> runScannedWithRemote name $ Bit.pull defOpts
                ["--accept-remote"]         -> runScannedUpstream $ Bit.pull arOpts
                ["--manual-merge"]          -> runScannedUpstream $ Bit.pull mmOpts
                [name, "--accept-remote"]   -> runScannedWithRemote name $ Bit.pull arOpts
                ["--accept-remote", name]   -> runScannedWithRemote name $ Bit.pull arOpts
                [name, "--manual-merge"]    -> runScannedWithRemote name $ Bit.pull mmOpts
                ["--manual-merge", name]    -> runScannedWithRemote name $ Bit.pull mmOpts
                -- pull with extra flags (e.g. pull --rebase, pull --ff-only)
                -- Needs working tree sync since pull can change HEAD
                _                           -> do
                    scanAndWrite
                    env <- baseEnv
                    let pullAction = do
                            oldHead <- liftIO getLocalHeadE
                            code <- liftIO $ Git.runGitRawIn prefix ("pull" : drop 1 cmd)
                            when (code == ExitSuccess) $
                                Bit.syncWorkingTreeFromDiff oldHead
                            pure code
                    runBitM env pullAction >>= exitWith

        -- Catch-all: passthrough to git in .bit/index/ for known commands
        -- with unmatched arg patterns (e.g. push -v, remote -v, remote rename)
        _                               -> Git.runGitRawAt (bitDir </> "index") cmd >>= exitWith
