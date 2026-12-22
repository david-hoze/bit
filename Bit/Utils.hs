{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Utility functions for bit.
--
-- This module provides path utilities and re-exports atomic file operations
-- from 'Bit.IO.AtomicWrite'.
module Bit.Utils
  ( -- * Path utilities
    toPosix
  , isBitPath
  , filterOutBitPaths
  
    -- * Formatting utilities
  , formatBytes
  , trimGitOutput
  , shortRefDisplay
  
    -- * Atomic file writes (re-exported from Bit.IO.AtomicWrite)
  , atomicWriteFile
  , atomicWriteFileStr
  , atomicCopyFile
  , atomicWriteFileWithLock
  
    -- * Directory locking (re-exported from Bit.IO.AtomicWrite)
  , DirWriteLock
  , newDirWriteLock
  , withDirWriteLock
  
    -- * Lock registry (re-exported from Bit.IO.AtomicWrite)
  , LockRegistry
  , newLockRegistry
  , withLockedDir
  ) where

import Data.List (isPrefixOf, isInfixOf)
import Bit.Types (FileEntry(..), Path(unPath))
import Bit.IO.AtomicWrite
    ( atomicWriteFile
    , atomicWriteFileStr
    , atomicCopyFile
    , atomicWriteFileWithLock
    , DirWriteLock
    , newDirWriteLock
    , withDirWriteLock
    , LockRegistry
    , newLockRegistry
    , withLockedDir
    )

-- | Convert Windows backslashes to forward slashes (e.g. for rclone paths).
toPosix :: FilePath -> FilePath
toPosix = map (\c -> if c == '\\' then '/' else c)

-- | True if the path is or is under .bit (bit metadata, not user content).
isBitPath :: FilePath -> Bool
isBitPath p = p == ".bit" || ".bit" `isPrefixOf` p || "/.bit" `isInfixOf` p || "\\.bit" `isInfixOf` p

-- | True if the path is under cas/ (content-addressed store, remote infrastructure).
isCASPath :: FilePath -> Bool
isCASPath p = p == "cas" || "cas/" `isPrefixOf` p || "cas\\" `isPrefixOf` p

-- | Remove infrastructure paths (.bit/ and cas/) from a list of file entries.
filterOutBitPaths :: [FileEntry] -> [FileEntry]
filterOutBitPaths = filter (\e -> let path = unPath e.path in not (isBitPath path) && not (isCASPath path))

-- | Format bytes in human-readable form (B, KB, MB, GB, TB).
-- Uses 1 decimal place for KB and above, 1024 base.
formatBytes :: Integer -> String
formatBytes bytes
    | bytes < 1024                  = show bytes ++ " B"
    | bytes < 1024 * 1024           = formatWith (fromIntegral bytes / 1024) ++ " KB"
    | bytes < 1024 * 1024 * 1024    = formatWith (fromIntegral bytes / (1024 * 1024)) ++ " MB"
    | bytes < 1024 * 1024 * 1024 * 1024 = formatWith (fromIntegral bytes / (1024 * 1024 * 1024)) ++ " GB"
    | otherwise                     = formatWith (fromIntegral bytes / (1024 * 1024 * 1024 * 1024)) ++ " TB"
  where
    formatWith :: Double -> String
    formatWith n = showFixed 1 n
    
    -- Show a double with exactly 1 decimal place
    showFixed :: Int -> Double -> String
    showFixed decimals n =
        let multiplier = 10 ^ decimals
            rounded = fromIntegral (round (n * multiplier) :: Integer) / multiplier
        in show rounded

-- | Trim whitespace from git output (newlines, spaces, tabs, carriage returns).
-- Git commands often return commit hashes or refs with trailing newlines.
trimGitOutput :: String -> String
trimGitOutput = filter (\c -> c /= ' ' && c /= '\n' && c /= '\r' && c /= '\t')

-- | Abbreviate a ref/hash for display (git-style 7 chars).
shortRefDisplay :: String -> String
shortRefDisplay = take 7
