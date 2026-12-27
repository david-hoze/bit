-- | The ONLY place in the codebase that runs @ssh@ itself. (git and rclone run
-- it too, with the options from 'sshOptions'.)
module Bit.Ssh.Run
    ( sshOptions
    , runBitThere
    ) where

import Control.Exception (IOException, try)
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.List (stripPrefix)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import System.Exit (ExitCode)
import System.IO (hClose, hIsTerminalDevice, stdin)
import System.Process (CreateProcess(..), StdStream(..), proc, waitForProcess, withCreateProcess)

import Bit.Ssh.Target (SshTarget, sshDestination, sshPortArgs)

-- | Options for every ssh connection: give up on a computer that doesn't
-- answer, and without a terminal fail rather than ask for a password.
sshOptions :: IO [String]
sshOptions = do
    canAsk <- hIsTerminalDevice stdin
    pure $ ["-o", "ConnectTimeout=10", "-o", "ServerAliveInterval=15"]
        ++ if canAsk then [] else ["-o", "BatchMode=yes"]

-- | Run bit on the other computer, and return its output. What it (or ssh)
-- prints to stderr goes to ours. The first argument says where bit is there.
runBitThere :: FilePath -> SshTarget -> [String] -> IO (ExitCode, String)
runBitThere bitThere target args = do
    options <- sshOptions
    let command = proc "ssh" $ options ++ sshPortArgs target
            ++ ["--", sshDestination target, remoteCommand bitThere args]
    withCreateProcess command { std_in = CreatePipe, std_out = CreatePipe } $ \mIn mOut _ ph -> do
        traverse_ (\h -> try (hClose h) :: IO (Either IOException ())) mIn
        out <- maybe (pure BS.empty) BS.hGetContents mOut
        code <- waitForProcess ph
        pure (code, T.unpack (decodeUtf8With lenientDecode out))

-- | The command line for the shell there. A command run over ssh often gets a
-- short PATH and no locale: the usual places for bit are added to the PATH, and
-- file names need a UTF-8 locale.
remoteCommand :: FilePath -> [String] -> String
remoteCommand bitThere args = "sh -c " ++ shellQuote (concat
    [ "case \"${LC_ALL:-${LC_CTYPE:-$LANG}}\" in *[Uu][Tt][Ff]*) ;; *) LC_ALL=C.UTF-8; export LC_ALL;; esac; "
    , "PATH=\"$PATH:$HOME/.local/bin:$HOME/.cabal/bin\"; export PATH; "
    , "exec ", program, " ", unwords (map shellQuote args)
    ])
  where
    program = maybe (shellQuote bitThere) (("\"$HOME\"/" ++) . shellQuote) (stripPrefix "~/" bitThere)

shellQuote :: String -> String
shellQuote s = "'" ++ concatMap escape s ++ "'"
  where
    escape '\'' = "'\\''"
    escape c    = [c]
