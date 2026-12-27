{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}

module Bit.Core
    ( -- Repo initialization
      init
    , initializeRepoAt
    , InitOptions(..)
    , defaultInitOptions

      -- Git passthrough (these take args from the CLI)
    , add
    , commit
    , diff
    , log
    , lsFiles
    , restore
    , checkout
    , revert
    , status
    , reset
    , rm
    , mv
    , branch
    , merge
    , syncWorkingTreeFromDiff

      -- Core sync operations
    , push
    , PushOptions(..)
    , EmptyRemotePolicy(..)
    , pull
    , fetch

      -- Verification
    , VerifyTarget(..)
    , RepairMode(..)
    , HashMode(..)
    , verify
    , repair
    , hydrate
    , fsck

      -- Remote management
    , remoteAdd
    , remoteShow

      -- Config and CAS
    , configGet
    , configSet
    , configList
    , configGetWithRoot
    , configSetWithRoot
    , configListWithRoot
    , knownConfigKeys
    , casBackfill
    , casGc
    , casRehash
    , lockPaths
    , unlockPaths
    , listLocks

      -- Merge management
    , mergeContinue
    , mergeAbort

      -- Branch management
    , unsetUpstream

      -- Import / Export
    , importRepo
    , exportRepo

      -- Git router
    , becomeGit
    , becomeBit

      -- Types re-exported for Commands.hs
    , PullMode(..)
    , PullOptions(..)
    , defaultPullOptions
    ) where

import Prelude hiding (init, log)
import Bit.Core.Helpers (PullMode(..), PullOptions(..), defaultPullOptions)
import Bit.Core.Init (init, initializeRepoAt, InitOptions(..), defaultInitOptions)
import Bit.Git.Passthrough
    ( add
    , commit
    , diff
    , log
    , lsFiles
    , restore
    , checkout
    , revert
    , status
    , reset
    , rm
    , mv
    , branch
    , merge
    , mergeContinue
    , mergeAbort
    , unsetUpstream
    , syncWorkingTreeFromDiff
    )
import Bit.Core.Push (push, PushOptions(..), EmptyRemotePolicy(..))
import Bit.Core.Pull (pull)
import Bit.Core.Fetch (fetch)
import Bit.Core.RemoteManagement (remoteAdd, remoteShow)
import Bit.Core.Config (configGet, configSet, configList, configGetWithRoot, configSetWithRoot, configListWithRoot, knownConfigKeys)
import Bit.Core.Verify (VerifyTarget(..), RepairMode(..), HashMode(..), verify, repair, hydrate, fsck, casBackfill)
import Bit.Core.CasGc (casGc)
import Bit.Core.CasRehash (casRehash)
import Bit.Core.Locks (lockPaths, unlockPaths, listLocks)
import Bit.Core.Import (importRepo)
import Bit.Core.Export (exportRepo)
import Bit.Core.BecomeGit (becomeGit, becomeBit)

