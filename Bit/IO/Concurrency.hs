{-# LANGUAGE LambdaCase #-}

-- | Concurrency utilities for bounded parallel execution.
--
-- This module provides helpers for running IO-bound operations in parallel
-- with bounded concurrency to avoid backpressure (too many concurrent IO
-- operations overwhelming the OS).
--
-- The concurrency levels are based on the number of available CPU cores
-- (from 'getNumCapabilities') and scaled appropriately for different workload
-- types (file IO, network IO, etc.).
module Bit.IO.Concurrency
  ( -- * Concurrency level calculation
    ioConcurrency
  , networkConcurrency
  
    -- * Concurrency control
  , Concurrency(..)
  , runConcurrently
  , runConcurrentlyBounded
  
  , mapConcurrentlyBounded
  ) where

import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (replicateConcurrently)
import qualified Data.IntMap.Strict as IntMap
import Data.IORef (atomicModifyIORef', newIORef)

-- | Concurrency mode for running operations.
data Concurrency
  = Parallel Int  -- ^ Run up to N operations in parallel
  | Sequential    -- ^ Run operations one at a time (for debugging or benchmarking)
  deriving (Show, Eq)

-- | Standard concurrency level for IO-bound file operations.
-- Scales with available cores, bounded to avoid backpressure.
--
-- For IO-bound work (file reads, hashing), threads spend most time waiting
-- on IO, so we use a multiplier of 4× cores. This provides good parallelism
-- without overwhelming the disk subsystem.
--
-- Minimum of 4 ensures reasonable performance even on single-core systems.
ioConcurrency :: IO Int
ioConcurrency = max 4 . (* 4) <$> getNumCapabilities

-- | Lower concurrency for network/subprocess operations.
--
-- Network and subprocess operations have additional constraints:
-- - Each subprocess has OS overhead
-- - Cloud APIs may have rate limits
-- - Network bandwidth is shared
--
-- We use a lower multiplier (2× cores) and cap at 8 to avoid overwhelming
-- remote services or the network stack.
networkConcurrency :: IO Int
networkConcurrency = min 8 . max 2 . (* 2) <$> getNumCapabilities

-- | Run an action over a list with the specified concurrency level.
--
-- When 'Sequential', operations run one at a time with 'mapM'.
-- When 'Parallel 0', auto-detects based on CPU cores (IO-bound level).
-- When 'Parallel n', operations run with bounded parallelism using 'mapConcurrentlyBounded'.
runConcurrently :: Concurrency -> (a -> IO b) -> [a] -> IO [b]
runConcurrently Sequential f xs = mapM f xs
runConcurrently (Parallel 0) f xs = do
  n <- ioConcurrency
  mapConcurrentlyBounded n f xs
runConcurrently (Parallel n) f xs = mapConcurrentlyBounded n f xs

-- | Like 'runConcurrently' but takes the bound as a direct Int parameter.
-- Useful when you already have a computed concurrency level.
runConcurrentlyBounded :: Int -> (a -> IO b) -> [a] -> IO [b]
runConcurrentlyBounded = mapConcurrentlyBounded

-- | Bounded parallel map: runs up to @bound@ actions concurrently.
--
-- Starts @bound@ workers that take items from a shared queue, and returns the
-- results in input order. An exception in any action stops the others.
--
-- One thread per item would be simpler, but each keeps a stack of some 30 KB
-- until the whole map is done: 10,000 files took 300 MB.
mapConcurrentlyBounded :: Int -> (a -> IO b) -> [a] -> IO [b]
mapConcurrentlyBounded bound f xs = do
    queue <- newIORef (zip [0 :: Int ..] xs)
    let next = atomicModifyIORef' queue $ \case
            []          -> ([], Nothing)
            item : rest -> (rest, Just item)
        worker done = next >>= \case
            Nothing     -> pure done
            Just (i, x) -> do
                y <- f x
                worker ((i, y) : done)
    results <- replicateConcurrently (max 1 bound) (worker [])
    pure (IntMap.elems (IntMap.fromList (concat results)))
