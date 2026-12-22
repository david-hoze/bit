{-# LANGUAGE DataKinds #-}

-- | Reassemble a file from its CDC chunks stored in CAS.
module Bit.CDC.Reassemble
  ( reassembleFile
  , verifyReassembledFile
  ) where

import qualified Data.ByteString as BS
import Control.Monad (when)
import Data.Foldable (traverse_)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import System.IO (IOMode(WriteMode), withBinaryFile)

import Bit.CAS (casBlobPath)
import Bit.CDC.Store (hasAllChunksInCas)
import Bit.CDC.Types (ChunkRef(..), ChunkManifest(..))
import Bit.Config.Metadata (hashFileLike)
import Bit.Types (hashToText)

-- | Reassemble a file from chunks in CAS. Appends each chunk blob in order to
-- the destination path, holding one chunk in memory at a time.
-- Returns False, leaving the destination untouched, if any chunk is missing
-- from CAS.
reassembleFile :: FilePath -> ChunkManifest -> FilePath -> IO Bool
reassembleFile casDir manifest destPath = do
  complete <- hasAllChunksInCas casDir manifest
  when complete $ do
    createDirectoryIfMissing True (takeDirectory destPath)
    withBinaryFile destPath WriteMode $ \h ->
      traverse_ (\cr -> BS.readFile (casBlobPath casDir (crHash cr)) >>= BS.hPut h)
                (cmChunks manifest)
  pure complete

-- | Reassemble and verify that the result matches the expected file hash.
verifyReassembledFile :: FilePath -> ChunkManifest -> FilePath -> IO Bool
verifyReassembledFile casDir manifest destPath = do
  ok <- reassembleFile casDir manifest destPath
  if not ok
    then pure False
    else do
      actualHash <- hashFileLike (cmFileHash manifest) destPath
      pure (hashToText actualHash == hashToText (cmFileHash manifest))
