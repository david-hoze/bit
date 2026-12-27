-- | What the two computers say to each other when bit uses an SSH remote.
--
-- The one that pushes or pulls runs @bit receive-push \<version> \<request>@ on
-- the other. The reply is a banner line, then one line per item.
module Bit.Ssh.Protocol
    ( receiveCommand
    , protocolVersion
    , banner
    , parseReply
    , Request(..)
    , PushRequest(..)
    , encodeRequest
    , decodeRequest
    , VerifyDepth(..)
    , PlanItem(..)
    , encodePlanItem
    , decodePlanItem
    , VerifyLine(..)
    , encodeVerifyLine
    , decodeVerifyLine
    , encodeState
    , decodeState
    , incomingPrefix
    ) where

import Data.List (intercalate, stripPrefix)
import Text.Read (readMaybe)

import Bit.Remote (RemoteState(..))
import Bit.Scan.Verify (VerifyIssue(..))
import Bit.Types (ForceMode(..), Path(..))

-- | The internal command run on the other computer.
receiveCommand :: String
receiveCommand = "receive-push"

-- | Change this when either side needs something the other doesn't have yet.
protocolVersion :: String
protocolVersion = "1"

banner :: String
banner = "bit " ++ receiveCommand ++ " " ++ protocolVersion

-- | The lines after the banner, or the banner of another version if there is one.
-- Lines before it are ignored: a shell's startup files may print something.
parseReply :: String -> Either (Maybe String) [String]
parseReply out = case dropWhile (not . isBanner) (lines out) of
    (first : rest) | first == banner -> Right rest
                   | otherwise       -> Left (Just first)
    []                               -> Left Nothing
  where isBanner line = take (length anyBanner) line == anyBanner
        anyBanner = "bit " ++ receiveCommand ++ " "

-- | Pushed commits wait under this prefix until their files are in place.
incomingPrefix :: String
incomingPrefix = "refs/bit/incoming/"

data Request
    = Inspect                  -- ^ What is in the folder?
    | Init                     -- ^ Make it a bit repository
    | Plan PushRequest         -- ^ What has to change in the files? Changes nothing.
    | Prepare PushRequest      -- ^ Delete and move files
    | Finish PushRequest       -- ^ Check that the files are in place, then move the branch
    | VerifyFiles VerifyDepth  -- ^ Compare the files with the last commit

data PushRequest = PushRequest
    { prCommit   :: String        -- ^ The pushed commit
    , prExpected :: Maybe String  -- ^ Where the branch there must be now
    , prForce    :: ForceMode     -- ^ 'Force' gives up uncommitted work there
    }

data VerifyDepth
    = VerifyCached  -- ^ Hash only files that look changed since the last time
    | VerifyFull    -- ^ Hash every file
    | VerifySizes   -- ^ Compare sizes only

encodeRequest :: FilePath -> Request -> [String]
encodeRequest path request = [receiveCommand, protocolVersion] ++ case request of
    Inspect           -> ["inspect", path]
    Init              -> ["init", path]
    Plan push         -> "plan" : path : pushArgs push
    Prepare push      -> "prepare" : path : pushArgs push
    Finish push       -> "finish" : path : pushArgs push
    VerifyFiles depth -> ["verify", path, depthArg depth]
  where
    pushArgs push = [prCommit push, maybe "none" id (prExpected push), forceArg (prForce push)]
    forceArg Force = "force"
    forceArg _     = "safe"
    depthArg VerifyCached = "cached"
    depthArg VerifyFull   = "full"
    depthArg VerifySizes  = "sizes"

-- | The folder and request in the arguments after the version.
decodeRequest :: [String] -> Maybe (FilePath, Request)
decodeRequest args = case args of
    ["inspect", path]         -> Just (path, Inspect)
    ["init", path]            -> Just (path, Init)
    ("plan" : path : rest)    -> (,) path . Plan <$> pushRequest rest
    ("prepare" : path : rest) -> (,) path . Prepare <$> pushRequest rest
    ("finish" : path : rest)  -> (,) path . Finish <$> pushRequest rest
    ["verify", path, depth]   -> (,) path . VerifyFiles <$> lookup depth
        [("cached", VerifyCached), ("full", VerifyFull), ("sizes", VerifySizes)]
    _                         -> Nothing
  where
    pushRequest [commit, expected, force] =
        PushRequest commit (if expected == "none" then Nothing else Just expected)
            <$> lookup force [("force", Force), ("safe", NoForce)]
    pushRequest _ = Nothing

-- | One thing a push has to do to the files there.
data PlanItem
    = CopyFile FilePath           -- ^ Send this file
    | DeleteFile FilePath
    | MoveFile FilePath FilePath  -- ^ Same content under a new name
    | Blocked FilePath            -- ^ Has work that the push would destroy

encodePlanItem :: PlanItem -> String
encodePlanItem item = intercalate "\t" $ case item of
    CopyFile path    -> ["copy", path]
    DeleteFile path  -> ["delete", path]
    MoveFile old new -> ["move", old, new]
    Blocked path     -> ["blocked", path]

decodePlanItem :: String -> Maybe PlanItem
decodePlanItem line = case splitTabs line of
    ["copy", path]     -> Just (CopyFile path)
    ["delete", path]   -> Just (DeleteFile path)
    ["move", old, new] -> Just (MoveFile old new)
    ["blocked", path]  -> Just (Blocked path)
    _                  -> Nothing

data VerifyLine
    = CheckedFiles Int   -- ^ Number of files checked
    | SizeOnlyFiles Int  -- ^ Number of those checked by size only
    | Issue VerifyIssue

encodeVerifyLine :: VerifyLine -> String
encodeVerifyLine line = intercalate "\t" $ case line of
    CheckedFiles n         -> ["checked", show n]
    SizeOnlyFiles n        -> ["sizeonly", show n]
    Issue (Missing (Path path)) -> ["missing", path]
    Issue (HashMismatch (Path path) expected actual expectedSize actualSize) ->
        ["mismatch", path, expected, actual, show expectedSize, show actualSize]

decodeVerifyLine :: String -> Maybe VerifyLine
decodeVerifyLine line = case splitTabs line of
    ["checked", n]    -> CheckedFiles <$> readMaybe n
    ["sizeonly", n]   -> SizeOnlyFiles <$> readMaybe n
    ["missing", path] -> Just (Issue (Missing (Path path)))
    ["mismatch", path, expected, actual, expectedSize, actualSize] ->
        Issue <$> (HashMismatch (Path path) expected actual <$> readMaybe expectedSize <*> readMaybe actualSize)
    _                 -> Nothing

encodeState :: RemoteState -> String
encodeState state = intercalate "\t" $ case state of
    StateEmpty               -> ["empty"]
    StateValidBit            -> ["repo"]
    StateNonBitOccupied names -> "occupied" : names
    StateNetworkError err    -> ["error", err]

decodeState :: String -> Maybe RemoteState
decodeState line = case splitTabs line of
    ["empty"]            -> Just StateEmpty
    ["repo"]             -> Just StateValidBit
    ("occupied" : names) -> Just (StateNonBitOccupied names)
    _                    -> stripPrefix "error\t" line >>= Just . StateNetworkError

splitTabs :: String -> [String]
splitTabs s = case break (== '\t') s of
    (field, _ : rest) -> field : splitTabs rest
    (field, [])       -> [field]
