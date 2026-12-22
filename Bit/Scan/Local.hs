{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bit.Scan.Local
  ( scanWorkingDir
  , scanWorkingDirWithAbort
  , scanWorkingDirWithAbort'
  , HashMode(..)
  , ScanResult(..)
  , ScanPhase(..)
  , writeMetadataFiles
  , cleanOrphanMetadata

  , readMetadataFile
  , listMetadataPaths
  , getFileHashAndSize
  , hashAndClassifyFile
  , binaryExtensions
  , FileEntry(..)
  , EntryKind(..)
  ) where

import Bit.Types (Hash(..), HashAlgo(..), FileEntry(..), EntryKind(..), ContentType(..), hashToText, Path(..))
import System.FilePath
import System.Directory
    ( doesDirectoryExist,
      doesFileExist,
      listDirectory,
      getFileSize,
      createDirectoryIfMissing,
      copyFileWithMetadata,
      getModificationTime,
      makeAbsolute,
      removeFile,
      removeDirectory )
import System.IO (withFile, IOMode(ReadMode), hIsEOF, hPutStr, hPutStrLn, hIsTerminalDevice, hFlush, stderr, stdin)
import Data.List (dropWhileEnd, isPrefixOf, maximumBy)
import Data.Either (isRight)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import qualified Data.ByteString as BS
import Control.Monad (void, when, forM_, filterM)
import Data.Foldable (traverse_)
import Data.Text.Encoding (decodeUtf8, decodeUtf8', encodeUtf8)
import Data.Char (toLower)
import qualified Bit.Config.File as ConfigFile
import Bit.Utils (atomicWriteFileStr, formatBytes)
import Bit.Config.Metadata (MetaContent(..), readMetadataOrComputeHash, parseMetadata, hashFile, hashFileWith, hashAlgoOf, serializeMetadata)
import Bit.Core.Config (getCoreModeWithRoot, getHashAlgoWithRoot, BitMode(..))
import Bit.CAS (writeBlobToCas)
import Bit.CDC.Config (getCdcConfig)
import Bit.CDC.Types (ChunkConfig(..))
import Bit.CDC.Store (writeChunkedBlobToCas)
import qualified Data.Set as Set
import qualified Crypto.Hash.MD5 as MD5
import Data.ByteString.Base16 (encode)
import qualified Data.Text as T
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent (getNumCapabilities, forkIO, threadDelay, killThread)
import Control.Concurrent.QSem (newQSem, waitQSem, signalQSem)
import Control.Exception (bracket_, finally)
import Bit.Progress.Report (reportProgress, clearProgress, enableProgressMode, disableProgressMode)
import Data.IORef (IORef, newIORef, readIORef, atomicModifyIORef')
import Data.Time.Clock (getCurrentTime, diffUTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Bit.IO.Concurrency (Concurrency(..), ioConcurrency)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import qualified Bit.Git.Run as Git

-- | Resolve the .bit root directory from a working directory root.
-- Follows bitlink files (e.g. "bitdir: /abs/path") for separated git dirs.
resolveBitRoot :: FilePath -> IO (Maybe FilePath)
resolveBitRoot root = do
    let dotBit = root </> ".bit"
    isDir <- doesDirectoryExist dotBit
    if isDir then pure (Just dotBit)
    else do
        isFile <- doesFileExist dotBit
        if isFile then do
            bs <- BS.readFile dotBit
            let content = either (const "") T.unpack (decodeUtf8' bs)
            case lines content of
                (firstLine:_) -> pure (Just (drop 8 (filter (/= '\r') firstLine)))
                [] -> pure Nothing
        else pure Nothing

-- Binary file extensions that should never be treated as text (hardcoded, not configurable)
binaryExtensions :: [String]
binaryExtensions = [".mp4", ".zip", ".bin", ".exe", ".dll", ".so", ".dylib", ".jpg", ".jpeg", ".png", ".gif", ".pdf", ".gz", ".bz2", ".xz", ".tar", ".rar", ".7z", ".iso", ".img", ".dmg", ".deb", ".rpm", ".msi"]

-- | Whether verification hashes file contents when that would be slow.
data HashMode
  = HashAsk       -- ^ Ask on slow storage; without a terminal, check sizes only
  | HashFull      -- ^ Always hash every file
  | HashSizeOnly  -- ^ Never hash binary files, compare sizes
  deriving (Show, Eq)

-- | Result of a scan that may skip some files.
data ScanResult = ScanResult
  { srEntries :: [FileEntry]          -- ^ Files with hashes (cache hits + completed hashes)
  , srSkipped :: [(FilePath, Integer)] -- ^ (relPath, fileSize) where hashing was skipped
  }

-- | Internal: a file that needs hashing (cache miss).
data FileToHash = FileToHash
  { fthRel   :: !FilePath   -- ^ Relative path
  , fthFull  :: !FilePath   -- ^ Absolute path
  , fthSize  :: !Integer    -- ^ File size
  , fthMtime :: !Integer    -- ^ Modification time (POSIX seconds)
  }

-- | Phase callbacks for scan progress reporting.
data ScanPhase
    = PhaseCollected Int                    -- ^ N files found
    | PhaseCacheResult Int Int Integer      -- ^ cached, needsHashing, totalBytesNeeded
    | PhaseAllCached Int                    -- ^ all N files cached
    deriving (Show, Eq)

-- | Single-pass file hash and classification. Returns (hash, contentType).
-- For large files or binary extensions: streams hash only, returns BinaryContent.
-- For others: reads first 8KB for text classification, then streams remaining chunks for hash.
-- When mBytesRef is provided, updates it with bytes read per chunk for live progress.
hashAndClassifyFile :: FilePath -> Integer -> ConfigFile.TextConfig -> HashAlgo -> Maybe (IORef Integer) -> IO (Hash 'MD5, ContentType)
hashAndClassifyFile filePath size config algo mBytesRef = do
    let ext = map toLower (takeExtension filePath)
        bump chunk = case mBytesRef of
            Just ref -> atomicModifyIORef' ref (\b -> (b + fromIntegral (BS.length chunk), ()))
            Nothing  -> pure ()

    case algo of
      -- MD5 (default) keeps the original single-pass, byte-counted fast paths.
      MD5 -> hashAndClassifyMd5 filePath size config ext bump
      -- Other algorithms hash with the shared streaming primitive and classify
      -- separately. This is the migration / opt-in path; correctness over the
      -- extra read of the first 8 KB for classification.
      _ -> do
        h  <- hashFileWith algo filePath
        ct <- classifyContentType filePath size config ext
        bumpWhole size mBytesRef
        pure (h, ct)

-- | Bump the progress byte-counter by a whole file size at once (used when the
-- hash is computed by a streaming primitive that does not call @bump@ per read).
bumpWhole :: Integer -> Maybe (IORef Integer) -> IO ()
bumpWhole size = maybe (pure ()) (\ref -> atomicModifyIORef' ref (\b -> (b + size, ())))

-- | Classify a file as text or binary without hashing it. Mirrors the
-- classification embedded in the MD5 fast path.
classifyContentType :: FilePath -> Integer -> ConfigFile.TextConfig -> String -> IO ContentType
classifyContentType filePath size config ext
  | size >= ConfigFile.textSizeLimit config || ext `elem` binaryExtensions = pure BinaryContent
  | otherwise = withFile filePath ReadMode $ \handle -> do
      firstChunk <- BS.hGet handle 8192
      let trimmed = trimIncompleteUtf8 firstChunk
      pure $ if not (BS.elem 0 firstChunk)
                && not (BS.null trimmed && not (BS.null firstChunk))
                && isRight (decodeUtf8' trimmed)
             then TextContent else BinaryContent

-- | Original MD5 single-pass hash-and-classify (unchanged behavior).
hashAndClassifyMd5 :: FilePath -> Integer -> ConfigFile.TextConfig -> String -> (BS.ByteString -> IO ()) -> IO (Hash 'MD5, ContentType)
hashAndClassifyMd5 filePath size config ext bump = do
    -- Fast path: large files or known binary extensions - just stream hash
    if size >= ConfigFile.textSizeLimit config || ext `elem` binaryExtensions
        then do
            h <- streamHash bump filePath
            pure (h, BinaryContent)
        else
            -- Single-pass: read first 8KB for classification, continue streaming for hash
            withFile filePath ReadMode $ \handle -> do
                firstChunk <- BS.hGet handle 8192
                bump firstChunk
                -- Trim trailing incomplete UTF-8 sequence before decoding.
                -- hGet may cut a multi-byte character in half at the chunk boundary,
                -- which would make decodeUtf8' fail on valid UTF-8 text.
                let trimmed = trimIncompleteUtf8 firstChunk
                    -- If trimming removed everything (e.g. file is just \xff),
                    -- the file is binary, not valid UTF-8 text
                    contentType = if not (BS.elem 0 firstChunk)
                                    && not (BS.null trimmed && not (BS.null firstChunk))
                                    && isRight (decodeUtf8' trimmed)
                                  then TextContent else BinaryContent

                -- Continue streaming hash from where we left off
                let loop !ctx = do
                        eof <- hIsEOF handle
                        if eof
                            then do
                                let md5hex = decodeUtf8 (encode (MD5.finalize ctx))
                                pure (Hash (T.pack "md5:" <> md5hex))
                            else do
                                chunk <- BS.hGet handle 65536
                                bump chunk
                                loop (MD5.update ctx chunk)

                -- Start with first chunk already included
                h <- loop (MD5.update MD5.init firstChunk)
                pure (h, contentType)
  where
    -- Stream hash for files we're not classifying
    streamHash :: (BS.ByteString -> IO ()) -> FilePath -> IO (Hash 'MD5)
    streamHash bumpFn fp = withFile fp ReadMode $ \h -> do
        let loop !ctx = do
                eof <- hIsEOF h
                if eof
                    then do
                        let md5hex = decodeUtf8 (encode (MD5.finalize ctx))
                        pure (Hash (T.pack "md5:" <> md5hex))
                    else do
                        chunk <- BS.hGet h 65536
                        bumpFn chunk
                        loop (MD5.update ctx chunk)
        loop MD5.init

-- | Trim trailing bytes that form an incomplete UTF-8 sequence.
-- Handles two cases: (1) trailing continuation bytes without enough to complete
-- the sequence, and (2) a trailing lead byte with no continuation bytes at all.
trimIncompleteUtf8 :: BS.ByteString -> BS.ByteString
trimIncompleteUtf8 bs
    | BS.null bs = bs
    | otherwise =
        let len = BS.length bs
            lastByte = BS.index bs (len - 1)
        in if lastByte < 0x80
            then bs  -- ASCII — complete
            else
                -- Count trailing continuation bytes (10xxxxxx = 0x80..0xBF)
                let trailingConts = length $ takeWhile isCont $
                        map (BS.index bs) [len-1, len-2 .. 0]
                    isCont b = b >= 0x80 && b < 0xC0
                in if trailingConts == 0
                    -- Last byte is a lead byte (0xC0+) with no continuations — incomplete
                    then BS.take (len - 1) bs
                    else
                        let pos = len - trailingConts - 1  -- Position of the lead byte
                        in if pos < 0 then BS.empty
                           else let lead = BS.index bs pos
                                    expected  -- How many continuation bytes this lead expects
                                        | lead < 0xC0 = 0  -- Not a valid lead byte
                                        | lead < 0xE0 = 1  -- 2-byte sequence
                                        | lead < 0xF0 = 2  -- 3-byte sequence
                                        | otherwise   = 3  -- 4-byte sequence
                                in if trailingConts == expected
                                    then bs  -- Complete sequence, nothing to trim
                                    else BS.take pos bs  -- Incomplete: drop lead + continuations

-- | Cache entry for file metadata to skip re-hashing unchanged files
data CacheEntry = CacheEntry
  { ceMtime :: Integer
  , ceSize :: Integer
  , ceHash :: Hash 'MD5
  , ceContentType :: ContentType
  } deriving (Show, Eq)

-- | Serialize cache entry to string format (isText for backward compatibility)
serializeCacheEntry :: CacheEntry -> String
serializeCacheEntry ce =
  "mtime: " ++ show (ceMtime ce) ++ "\n"
  ++ "size: " ++ show (ceSize ce) ++ "\n"
  ++ "hash: " ++ T.unpack (hashToText (ceHash ce)) ++ "\n"
  ++ "isText: " ++ show (ceContentType ce == TextContent) ++ "\n"

-- | Parse cache entry from string format
parseCacheEntry :: String -> Maybe CacheEntry
parseCacheEntry content = do
  let ls = lines content
  mtimeLine <- listToMaybe [ drop (length ("mtime: " :: String)) l
                           | l <- ls, "mtime: " `isPrefixOf` l ]
  sizeLine <- listToMaybe [ drop (length ("size: " :: String)) l
                          | l <- ls, "size: " `isPrefixOf` l ]
  hashLine <- listToMaybe [ drop (length ("hash: " :: String)) l
                          | l <- ls, "hash: " `isPrefixOf` l ]
  isTextLine <- listToMaybe [ drop (length ("isText: " :: String)) l
                            | l <- ls, "isText: " `isPrefixOf` l ]
  mtime <- readMaybeInt (trim mtimeLine)
  size <- readMaybeInt (trim sizeLine)
  let hashVal = trim hashLine
  isText <- readMaybeBool (trim isTextLine)
  let contentType = if isText then TextContent else BinaryContent
  if null hashVal
    then Nothing
    else Just CacheEntry
      { ceMtime = mtime
      , ceSize = size
      , ceHash = Hash (T.pack hashVal)
      , ceContentType = contentType
      }
  where
    trim = dropWhileEnd isSpaceChar . dropWhile isSpaceChar
    isSpaceChar c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
    readMaybeInt s = case reads s of
      [(n, "")] -> Just n
      [(n, r)] | all isSpaceChar r -> Just n
      _ -> Nothing
    readMaybeBool s = case s of
      "True" -> Just True
      "False" -> Just False
      _ -> Nothing

-- | Load cache entry for a file, returns Nothing if missing or malformed
loadCacheEntry :: FilePath -> FilePath -> IO (Maybe CacheEntry)
loadCacheEntry root relPath = do
  mBitRoot <- resolveBitRoot root
  case mBitRoot of
    Nothing -> pure Nothing
    Just bitRoot -> do
      let cachePath = bitRoot </> "cache" </> relPath
      exists <- doesFileExist cachePath
      if not exists
        then pure Nothing
        else do
          -- Use strict bytestring reading to avoid lazy file handle issues on Windows
          bs <- BS.readFile cachePath
          pure $ either (const Nothing) (parseCacheEntry . T.unpack) (decodeUtf8' bs)

-- | Save cache entry for a file (non-atomic write, cache corruption is acceptable)
saveCacheEntry :: FilePath -> FilePath -> CacheEntry -> IO ()
saveCacheEntry root relPath entry = do
  mBitRoot <- resolveBitRoot root
  case mBitRoot of
    Nothing -> pure ()
    Just bitRoot -> do
      let cachePath = bitRoot </> "cache" </> relPath
      createDirectoryIfMissing True (takeDirectory cachePath)
      -- Use strict bytestring writing to ensure file handle is closed immediately
      BS.writeFile cachePath (encodeUtf8 (T.pack (serializeCacheEntry entry)))

-- | Collect all non-ignored file paths under root using git ls-files.
-- Uses --work-tree to point git at the project root, so git handles
-- .gitignore natively — globs, negation, **, directory patterns, everything.
-- Filters out files inside subrepo boundaries (.git/ or .bit/ subdirs).
-- Returns (files, dirs) where dirs are derived from the file paths.
collectNonIgnoredPaths :: FilePath -> IO ([FilePath], [FilePath])
collectNonIgnoredPaths root = do
    mBitRoot <- resolveBitRoot root
    let gitDir = case mBitRoot of
            Just bitRoot -> bitRoot </> "index" </> ".git"
            Nothing      -> root </> ".bit" </> "index" </> ".git"
    allFiles <- Git.listNonIgnoredFiles gitDir root
    -- Detect subrepo boundaries: subdirectories containing .git/ or .bit/
    -- Collect all unique first-level+ directory components from file paths
    let allDirs = Set.toList $ Set.fromList
                    [ d | f <- allFiles
                    , d <- allParentDirs f ]
    junctionMode <- lookupEnv "BIT_GIT_JUNCTION"
    let isJunction = junctionMode == Just "1"
    subrepos <- Set.fromList <$> filterM (isSubrepoDir isJunction root) allDirs
    -- Filter out files under subrepo boundaries
    let files = if Set.null subrepos then allFiles
                else filter (not . isUnderSubrepo subrepos) allFiles
        dirs = Set.toList $ Set.fromList
                 [ d | f <- files
                 , let d = takeDirectory f
                 , d /= "." && d /= "" ]
    pure (files, dirs)
  where
    -- All parent directory paths for a relative file path
    -- e.g. "a/b/c.txt" -> ["a", "a/b"]
    allParentDirs :: FilePath -> [FilePath]
    allParentDirs f = go (takeDirectory f)
      where
        go d | d == "." || d == "" = []
             | otherwise = go (takeDirectory d) ++ [d]

    -- Check if a directory is a subrepo boundary
    isSubrepoDir :: Bool -> FilePath -> FilePath -> IO Bool
    isSubrepoDir isJunction r dir = do
        hasGitDir <- doesDirectoryExist (r </> dir </> ".git")
        if hasGitDir then pure True
        else if isJunction then pure False  -- Skip .bit check in junction mode
        else doesDirectoryExist (r </> dir </> ".bit")

    -- Check if a file path is under any subrepo boundary
    isUnderSubrepo :: Set.Set FilePath -> FilePath -> Bool
    isUnderSubrepo subrepos f =
        any (`Set.member` subrepos) (allParentDirs f)

-- | Load the force-binary set from .bit/force-binary (local) and .bitbinary (shared).
-- Pipes all file paths through git check-ignore for each existing patterns file.
-- Returns the union of matched paths.
loadForceBinarySet :: FilePath -> FilePath -> [FilePath] -> IO (Set.Set FilePath)
loadForceBinarySet root bitRoot filePaths = do
    let gitDir = bitRoot </> "index" </> ".git"
        localFile = bitRoot </> "force-binary"
        sharedFile = root </> ".bitbinary"
    localSet <- do
        exists <- doesFileExist localFile
        if exists then Git.checkForceBinary gitDir localFile filePaths
                  else pure Set.empty
    sharedSet <- do
        exists <- doesFileExist sharedFile
        if exists then Git.checkForceBinary gitDir sharedFile filePaths
                  else pure Set.empty
    pure (Set.union localSet sharedSet)

-- | Bounded parallel map: runs up to @bound@ actions concurrently.
mapConcurrentlyBounded :: Int -> (a -> IO b) -> [a] -> IO [b]
mapConcurrentlyBounded bound f xs = do
    sem <- newQSem bound
    mapConcurrently (\x -> bracket_ (waitQSem sem) (signalQSem sem) (f x)) xs

-- | Progress reporter thread that periodically displays scan progress
progressLoop :: IORef Int -> Int -> IO ()
progressLoop counter total = go
  where
    go = do
        n <- readIORef counter
        let pct = (n * 100) `div` max 1 total
        reportProgress $ "Scanning... " ++ show n ++ "/" ++ show total ++ " files (" ++ show pct ++ "%)"
        threadDelay 50000  -- 50ms
        when (n < total) go

-- | Progress reporter for the hashing phase, showing files + bytes + percentage.
hashProgressLoop :: IORef Int -> IORef Integer -> Int -> Integer -> IO ()
hashProgressLoop fileCounter bytesCounter totalNewFiles totalBytes = go
  where
    go = do
        n <- readIORef fileCounter
        b <- readIORef bytesCounter
        let pct = if totalBytes > 0 then (b * 100) `div` totalBytes else 0
        reportProgress $ "Hashing: " ++ show n ++ "/" ++ show totalNewFiles
            ++ " files, " ++ formatBytes b ++ " / " ++ formatBytes totalBytes
            ++ " (" ++ show pct ++ "%)"
        threadDelay 50000
        when (n < totalNewFiles) go

-- | Format elapsed seconds as a human-readable string.
formatElapsed :: Double -> String
formatElapsed secs
    | secs < 1    = show (round (secs * 1000) :: Int) ++ " ms"
    | secs < 60   = show (round secs :: Int) ++ " s"
    | otherwise   = let mins = floor secs `div` 60 :: Int
                        remainSecs = round secs - mins * 60 :: Int
                    in show mins ++ " min " ++ show remainSecs ++ " s"

-- | Stat a file and check the hash cache.
-- Returns Right for cache hits, Left for files needing hashing.
statAndCheckCache :: FilePath -> HashAlgo -> (FilePath, FilePath) -> IO (Maybe (Either FileToHash FileEntry))
statAndCheckCache root algo (rel, fullPath) = do
    exists <- doesFileExist fullPath
    if not exists then pure Nothing else do
      size <- getFileSize fullPath
      mtime <- getModificationTime fullPath
      let mtimeInt = round (utcTimeToPOSIXSeconds mtime * 1000000000) :: Integer
      cached <- loadCacheEntry root rel
      case cached of
          Just ce | ceSize ce == fromIntegral size && ceMtime ce == mtimeInt
                    && hashAlgoOf (ceHash ce) == algo ->
              pure $ Just $ Right $ FileEntry
                  { path = Path rel
                  , kind = File (ceHash ce) (fromIntegral size) (ceContentType ce)
                  }
          _ -> pure $ Just $ Left $ FileToHash rel fullPath (fromIntegral size) mtimeInt

-- | Stat a file without checking cache — always requires hashing.
statNoCache :: FilePath -> (FilePath, FilePath) -> IO (Maybe (Either FileToHash FileEntry))
statNoCache _root (rel, fullPath) = do
    exists <- doesFileExist fullPath
    if not exists then pure Nothing else do
      size <- getFileSize fullPath
      mtime <- getModificationTime fullPath
      let mtimeInt = round (utcTimeToPOSIXSeconds mtime * 1000000000) :: Integer
      pure $ Just $ Left $ FileToHash rel fullPath (fromIntegral size) mtimeInt

-- | Hash a single file and save the result to cache.
-- When forceBinarySet is non-empty and the file's relative path is in it,
-- the classification is overridden to BinaryContent.
hashFileToEntry :: FilePath -> ConfigFile.TextConfig -> HashAlgo -> Set.Set FilePath -> Maybe (IORef Integer) -> FileToHash -> IO FileEntry
hashFileToEntry root config algo forceBinarySet mBytesRef fth = do
    (h, rawContentType) <- hashAndClassifyFile (fthFull fth) (fthSize fth) config algo mBytesRef
    let contentType = if Set.member (fthRel fth) forceBinarySet then BinaryContent else rawContentType
    saveCacheEntry root (fthRel fth) (CacheEntry (fthMtime fth) (fthSize fth) h contentType)
    pure $ FileEntry
        { path = Path (fthRel fth)
        , kind = File h (fthSize fth) contentType
        }

-- | Measure storage throughput by reading a sample from a file.
-- Reads up to 10 MB and returns estimated bytes per second.
measureThroughput :: FilePath -> IO Double
measureThroughput filePath = do
    let sampleSize = 10 * 1024 * 1024 :: Int
    start <- getCurrentTime
    bytesRead <- withFile filePath ReadMode $ \h -> do
        let loop !total
                | total >= sampleSize = pure total
                | otherwise = do
                    eof <- hIsEOF h
                    if eof then pure total
                    else do
                        chunk <- BS.hGet h 65536
                        loop (total + BS.length chunk)
        loop 0
    end <- getCurrentTime
    let elapsed = realToFrac (diffUTCTime end start) :: Double
    pure (fromIntegral bytesRead / max 0.001 elapsed)

-- | Estimate how long hashing will take and, if that is over the limit, ask
-- whether to do it. Returns True to skip hashing. Without a terminal there is
-- nobody to ask, so slow hashing is skipped.
askToSkipSlowHashing :: [FileToHash] -> Integer -> IO Bool
askToSkipSlowHashing needsHashing totalBytesNeeded = do
    -- Pick a large file for accurate throughput measurement
    -- (tiny files give meaningless results due to timer granularity)
    let sampleFile = case filter (\f -> fthSize f >= 1048576) needsHashing of
            (f:_) -> f
            []    -> maximumBy (\a b -> compare (fthSize a) (fthSize b)) needsHashing
    throughput <- measureThroughput (fthFull sampleFile)
    limitSecs <- slowHashLimitSecs
    let estimatedSecs = fromIntegral totalBytesNeeded / throughput
    if estimatedSecs <= limitSecs
        then pure False
        else do
            let mins = estimatedSecs / 60
                speedStr = formatBytes (round throughput :: Integer) ++ "/s"
            hPutStrLn stderr $ "Hashing is slow (" ++ speedStr
                ++ "). Estimated: " ++ show (ceiling mins :: Int)
                ++ " min for " ++ show (length needsHashing) ++ " files."
            isTTY <- hIsTerminalDevice stdin
            if isTTY
                then do
                    hPutStrLn stderr "Size-only verification covers most corruption cases."
                    hPutStr stderr "Continue full hashing? [y/N] "
                    hFlush stderr
                    response <- getLine
                    pure (response /= "y" && response /= "Y")
                else pure True

-- | Longest hashing time (in seconds) accepted without asking: 60, or
-- @BIT_SLOW_HASH_SECONDS@ if set to a number.
slowHashLimitSecs :: IO Double
slowHashLimitSecs = do
    mLimit <- lookupEnv "BIT_SLOW_HASH_SECONDS"
    pure $ fromMaybe 60 (mLimit >>= readMaybe)

-- | Main scan function. Always hashes all files (no bandwidth abort).
scanWorkingDir :: FilePath -> Concurrency -> IO [FileEntry]
scanWorkingDir root concurrencyMode = do
    mBitRoot <- resolveBitRoot root
    case mBitRoot of
      Nothing -> pure []
      Just bitRoot -> do
        config <- ConfigFile.readTextConfig
        algo <- getHashAlgoWithRoot bitRoot
        (filePaths, dirPaths) <- collectNonIgnoredPaths root
        forceBinarySet <- loadForceBinarySet root bitRoot filePaths

        let dirEntries = [FileEntry { path = Path rel, kind = Directory } | rel <- dirPaths]
            filesToHash = [(rel, root </> rel) | rel <- filePaths]

        let total = length filesToHash
        counter <- newIORef (0 :: Int)

        concurrency <- case concurrencyMode of
          Sequential  -> pure 1
          Parallel 0  -> ioConcurrency
          Parallel n  -> pure n

        let hashWithProgress (rel, fullPath) = do
                exists <- doesFileExist fullPath
                if not exists then pure Nothing else do
                  size <- getFileSize fullPath
                  mtime <- getModificationTime fullPath
                  let mtimeInt = round (utcTimeToPOSIXSeconds mtime * 1000000000) :: Integer
                  cached <- loadCacheEntry root rel
                  case cached of
                    Just ce | ceSize ce == fromIntegral size && ceMtime ce == mtimeInt
                              && hashAlgoOf (ceHash ce) == algo -> do
                      let ct = if Set.member rel forceBinarySet then BinaryContent else ceContentType ce
                      atomicModifyIORef' counter (\n -> (n + 1, ()))
                      pure $ Just $ FileEntry
                          { path = Path rel
                          , kind = File { fHash = ceHash ce, fSize = fromIntegral size, fContentType = ct }
                          }
                    _ -> do
                      (h, rawCt) <- hashAndClassifyFile fullPath (fromIntegral size) config algo Nothing
                      let contentType = if Set.member rel forceBinarySet then BinaryContent else rawCt
                      saveCacheEntry root rel (CacheEntry mtimeInt (fromIntegral size) h contentType)
                      atomicModifyIORef' counter (\n -> (n + 1, ()))
                      pure $ Just $ FileEntry
                          { path = Path rel
                          , kind = File { fHash = h, fSize = fromIntegral size, fContentType = contentType }
                          }

        let hashingAction = mapConcurrentlyBounded concurrency hashWithProgress filesToHash

        isTTY <- hIsTerminalDevice stderr
        mFileEntries <- if total > 50 && isTTY
            then do
                enableProgressMode
                reporterThread <- forkIO (progressLoop counter total)
                finally hashingAction $ do
                    killThread reporterThread
                    clearProgress
                    disableProgressMode
                    hPutStrLn stderr $ "Scanned " ++ show total ++ " files."
            else
                hashingAction

        pure $ dirEntries ++ catMaybes mFileEntries

-- | Scan with bandwidth detection. Measures storage throughput before committing
-- to hash all files. If estimated time exceeds the limit, prompts the user.
-- Returns entries (with hashes) and skipped file paths.
-- The Concurrency parameter controls hashing parallelism (Sequential = 1 thread).
scanWorkingDirWithAbort :: FilePath -> Concurrency -> Maybe (ScanPhase -> IO ()) -> IO ScanResult
scanWorkingDirWithAbort = scanWorkingDirWithAbort' False HashAsk

-- | Like 'scanWorkingDirWithAbort' but with an option to skip the hash cache.
-- When forceRehash is True, all files are re-hashed regardless of cache state.
-- The 'HashMode' can answer the slow-storage question in advance.
scanWorkingDirWithAbort' :: Bool -> HashMode -> FilePath -> Concurrency -> Maybe (ScanPhase -> IO ()) -> IO ScanResult
scanWorkingDirWithAbort' forceRehash hashMode root concurrencyMode mCallback = do
    mBitRoot <- resolveBitRoot root
    case mBitRoot of
      Nothing -> pure (ScanResult [] [])
      Just bitRoot -> do
        config <- ConfigFile.readTextConfig
        algo <- getHashAlgoWithRoot bitRoot
        (filePaths, dirPaths) <- collectNonIgnoredPaths root
        forceBinarySet <- loadForceBinarySet root bitRoot filePaths

        let dirEntries = [FileEntry { path = Path rel, kind = Directory } | rel <- dirPaths]
            filesToProcess = [(rel, root </> rel) | rel <- filePaths]

        -- Report collection phase
        traverse_ (\cb -> cb (PhaseCollected (length filesToProcess))) mCallback

        -- Phase 1: stat all files and check cache (skip cache when forceRehash)
        mStatResults <- if forceRehash
            then mapM (statNoCache root) filesToProcess
            else mapM (statAndCheckCache root algo) filesToProcess
        let statResults = catMaybes mStatResults
            cacheHits    = [e | Right e <- statResults]
            needsHashing = [fth | Left fth <- statResults]
            totalBytesNeeded = sum [fthSize fth | fth <- needsHashing]

        -- Report cache result phase
        if null needsHashing
            then traverse_ (\cb -> cb (PhaseAllCached (length cacheHits))) mCallback
            else traverse_ (\cb -> cb (PhaseCacheResult (length cacheHits) (length needsHashing) totalBytesNeeded)) mCallback

        -- Phase 2: bandwidth check — only if significant work remains
        shouldSkip <- case hashMode of
            HashFull     -> pure False
            HashSizeOnly -> pure True
            HashAsk
                | null needsHashing || totalBytesNeeded < 20 * 1024 * 1024 -> pure False
                | otherwise -> askToSkipSlowHashing needsHashing totalBytesNeeded

        if shouldSkip
            then pure $ ScanResult
                { srEntries = dirEntries ++ cacheHits
                , srSkipped = [(fthRel fth, fthSize fth) | fth <- needsHashing]
                }
            else do
                -- Phase 3: hash remaining files with progress
                let totalNewFiles = length needsHashing
                counter <- newIORef (0 :: Int)
                bytesHashedRef <- newIORef (0 :: Integer)
                concurrency <- case concurrencyMode of
                    Sequential  -> pure 1
                    Parallel 0  -> ioConcurrency
                    Parallel n  -> pure n

                let hashWithProgress fth = do
                        entry <- hashFileToEntry root config algo forceBinarySet (Just bytesHashedRef) fth
                        atomicModifyIORef' counter (\n -> (n + 1, ()))
                        pure entry

                let hashingAction = mapConcurrentlyBounded concurrency hashWithProgress needsHashing

                hashedEntries <- if totalNewFiles > 0
                    then do
                        isTTY <- hIsTerminalDevice stderr
                        hashStart <- getCurrentTime
                        if isTTY
                          then do
                            enableProgressMode
                            reporterThread <- forkIO (hashProgressLoop counter bytesHashedRef totalNewFiles totalBytesNeeded)
                            finally hashingAction $ do
                                killThread reporterThread
                                clearProgress
                                disableProgressMode
                                actualCount <- readIORef counter
                                actualBytes <- readIORef bytesHashedRef
                                hashEnd <- getCurrentTime
                                let elapsed = realToFrac (diffUTCTime hashEnd hashStart) :: Double
                                hPutStrLn stderr $ "Hashed " ++ show actualCount
                                    ++ " files (" ++ formatBytes actualBytes
                                    ++ ") in " ++ formatElapsed elapsed ++ "."
                          else do
                            result <- hashingAction
                            actualCount <- readIORef counter
                            actualBytes <- readIORef bytesHashedRef
                            hashEnd <- getCurrentTime
                            let elapsed = realToFrac (diffUTCTime hashEnd hashStart) :: Double
                            hPutStrLn stderr $ "Hashed " ++ show actualCount
                                ++ " files (" ++ formatBytes actualBytes
                                ++ ") in " ++ formatElapsed elapsed ++ "."
                            pure result
                    else hashingAction

                pure $ ScanResult
                    { srEntries = dirEntries ++ cacheHits ++ hashedEntries
                    , srSkipped = []
                    }

writeMetadataFiles :: FilePath -> [FileEntry] -> IO ()
writeMetadataFiles root entries = do
    mBitRoot <- resolveBitRoot root
    case mBitRoot of
      Nothing -> pure ()
      Just bitRoot -> do
        let metaRoot = bitRoot </> "index"
        createDirectoryIfMissing True metaRoot
        casDirAbs <- makeAbsolute (bitRoot </> "cas")

        -- Separate directories from files
        let (dirs, files) = partitionEntries entries

        -- First pass: create all directories sequentially (avoid race conditions)
        forM_ dirs $ \dirPath -> do
          let fullPath = metaRoot </> dirPath
          createDirectoryIfMissing True fullPath

        -- Second pass: create parent directories for files
        let parentDirs = Set.fromList [takeDirectory (unPath (path e)) | e <- files]
        forM_ parentDirs $ \dirPath -> do
          let fullPath = metaRoot </> dirPath
          createDirectoryIfMissing True fullPath

        -- Setup progress tracking
        let total = length files
        isTTY <- hIsTerminalDevice stderr
        counter <- newIORef (0 :: Int)
        skipped <- newIORef (0 :: Int)

        -- Start progress reporter thread if we're in a TTY and have enough files
        let shouldShowProgress = isTTY && total > 10
        reporterThread <- if shouldShowProgress
            then do
                enableProgressMode
                Just <$> forkIO (writeProgressLoop counter skipped total)
            else pure Nothing

        -- Third pass: write files in parallel (bounded concurrency)
        mode <- getCoreModeWithRoot bitRoot
        mCdcConfig <- getCdcConfig bitRoot
        caps <- getNumCapabilities
        let concurrency = max 4 (caps * 4)

        let writeWithProgress entry = do
                let metaPath = metaRoot </> unPath (path entry)
                case kind entry of
                  File { fHash, fSize, fContentType } -> do
                    -- Never overwrite a .git gitlink file in the index — the index
                    -- version (set up by git submodule add) has the correct gitdir:
                    -- path. The working directory copy has a path that doesn't resolve
                    -- from .bit/index/.
                    let isGitlink = takeFileName (unPath (path entry)) == ".git"
                    gitlinkExists <- if isGitlink then doesFileExist metaPath else pure False
                    -- Check if file is unchanged before writing
                    needsWrite <- if gitlinkExists then pure False
                                  else shouldWriteFile root metaPath entry fHash fSize fContentType
                    if needsWrite
                      then do
                        case fContentType of
                          TextContent -> do
                            -- For text files, copy the actual content directly
                            let actualPath = root </> unPath (path entry)
                            copyFileWithMetadata actualPath metaPath
                          BinaryContent -> do
                            -- For binary files, write metadata (hash + size). Spec: raw hash value; atomic write.
                            atomicWriteFileStr metaPath $
                              serializeMetadata (MetaContent fHash fSize)
                            -- In solid mode, store blob in CAS (use absolute path so it resolves correctly)
                            when (mode == ModeSolid) $ do
                              let actualPath = root </> unPath (path entry)
                              case mCdcConfig of
                                Just cfg | fSize >= fromIntegral (ccMinSize cfg) ->
                                  writeChunkedBlobToCas actualPath casDirAbs cfg fHash
                                _ -> writeBlobToCas actualPath casDirAbs fHash
                        atomicModifyIORef' counter (\n -> (n + 1, ()))
                      else do
                        atomicModifyIORef' skipped (\n -> (n + 1, ()))
                        atomicModifyIORef' counter (\n -> (n + 1, ()))
                  Directory -> pure ()  -- Already handled in first pass
                  Symlink _ -> pure ()  -- Symlinks handled separately

        finally
            (void $ mapConcurrentlyBounded concurrency writeWithProgress files)
            (do
                -- Clean up: kill reporter thread and finalize progress line
                traverse_ killThread reporterThread
                when shouldShowProgress $ do
                    n <- readIORef counter
                    s <- readIORef skipped
                    clearProgress
                    disableProgressMode
                    let written = n - s
                    hPutStr stderr $ "Wrote " ++ show written ++ " metadata files"
                    when (s > 0) $ hPutStr stderr $ " (skipped " ++ show s ++ " unchanged)"
                    hPutStrLn stderr "."
            )
  where
    partitionEntries :: [FileEntry] -> ([FilePath], [FileEntry])
    partitionEntries es =
      let dirs = [unPath (path e) | e <- es, case kind e of Directory -> True; _ -> False]
          files = [e | e <- es, case kind e of File{} -> True; _ -> False]
      in (dirs, files)
    
    writeProgressLoop :: IORef Int -> IORef Int -> Int -> IO ()
    writeProgressLoop counter skipped total = go
      where
        go = do
            n <- readIORef counter
            s <- readIORef skipped
            let pct = (n * 100) `div` max 1 total
                written = n - s
                msg = "Writing metadata... " ++ show written ++ "/" ++ show total ++ " files (" ++ show pct ++ "%)"
                      ++ if s > 0 then ", skipped " ++ show s else ""
            reportProgress msg
            threadDelay 50000  -- 50ms
            when (n < total) go

-- | Remove metadata files from .bit/index/ that no longer have corresponding
-- | Remove metadata files from .bit/index/ that no longer have corresponding
-- working tree files. Called after writeMetadataFiles so that git sees deletions.
-- Safe for verify: verify reads committed metadata from git history (FromCommit),
-- not from filesystem metadata files.
cleanOrphanMetadata :: FilePath -> [FileEntry] -> IO ()
cleanOrphanMetadata root entries = do
    mBitRoot <- resolveBitRoot root
    case mBitRoot of
      Nothing -> pure ()
      Just bitRoot -> do
        let metaRoot = bitRoot </> "index"
        existingMeta <- listMetadataPaths metaRoot
        -- Normalize to forward slashes: git ls-files returns "/" paths but
        -- listMetadataPaths uses </> which produces "\" on Windows.
        let toFwd = map (\c -> if c == '\\' then '/' else c)
            scannedSet = Set.fromList [toFwd (unPath (path e)) | e <- entries]
            orphans = filter (\p -> not (Set.member (toFwd p) scannedSet)) existingMeta
        forM_ orphans $ \orphan -> do
            let fullPath = metaRoot </> orphan
            isFile <- doesFileExist fullPath
            when isFile $ removeFile fullPath
        -- Clean up empty directories left behind (bottom-up)
        let orphanDirs = Set.fromList [takeDirectory (metaRoot </> o) | o <- orphans]
        forM_ orphanDirs $ \dir ->
            when (dir /= metaRoot) $ do
                isDir <- doesDirectoryExist dir
                when isDir $ do
                    contents <- listDirectory dir
                    let real = filter (\n -> n /= "." && n /= "..") contents
                    when (null real) $ removeDirectory dir

-- | Check if a metadata file needs to be written (returns True if write needed)
shouldWriteFile :: FilePath -> FilePath -> FileEntry -> Hash 'MD5 -> Integer -> ContentType -> IO Bool
shouldWriteFile root metaPath entry fHash fSize fContentType = do
  exists <- doesFileExist metaPath
  if not exists
    then pure True  -- File doesn't exist, must write
    else case fContentType of
      TextContent -> do
        -- For text files: compare mtime and size of source vs destination
        let sourcePath = root </> unPath (path entry)
        sourceMtime <- getModificationTime sourcePath
        sourceSize <- getFileSize sourcePath
        destMtime <- getModificationTime metaPath
        destSize <- getFileSize metaPath
        -- Write if mtime or size differs
        pure (sourceMtime /= destMtime || sourceSize /= destSize)
      BinaryContent -> do
        -- For binary files: existing file must be metadata format (hash+size).
        -- If it's a text content copy (from a previous text classification),
        -- force a rewrite to replace it with metadata.
        bs <- BS.readFile metaPath
        let txt = either (const "") T.unpack (decodeUtf8' bs)
        case parseMetadata txt of
          Nothing -> pure True  -- Not metadata format, must rewrite
          Just (MetaContent existingHash existingSize) ->
            pure (existingHash /= fHash || existingSize /= fSize)

-- | Parse a metadata file (hash/size lines) or read a text file and compute hash/size.
-- Returns Nothing if file is missing or invalid.
-- Text files in .rgit/index/ contain actual content; binary files contain metadata.
readMetadataFile :: FilePath -> IO (Maybe MetaContent)
readMetadataFile = readMetadataOrComputeHash

-- | List all metadata file paths under index dir, relative to index root.
listMetadataPaths :: FilePath -> IO [FilePath]
listMetadataPaths indexRoot = go indexRoot ""
  where
    go :: FilePath -> FilePath -> IO [FilePath]
    go full rel = do
      isDir <- doesDirectoryExist full
      if isDir
        then do
          names <- listDirectory full
          let skip name = name == "." || name == ".." || name == ".git"
          let children = [ (full </> name, if null rel then name else rel </> name) | name <- names, not (skip name) ]
          concat <$> mapM (\(p, r) -> go p r) children
        else do
          isFile <- doesFileExist full
          pure (if isFile then [rel] else [])

-- | Get hash and size of a file. Returns Nothing if file is missing or not a regular file.
getFileHashAndSize :: FilePath -> FilePath -> IO (Maybe MetaContent)
getFileHashAndSize root relPath = do
  let full = root </> relPath
  exists <- doesFileExist full
  if not exists then pure Nothing
  else do
    h <- hashFile full
    sz <- getFileSize full
    pure (Just (MetaContent h (fromIntegral sz)))
