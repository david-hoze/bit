-- | Addresses of SSH remotes: @ssh:\/\/[user\@]host[:port]\/path@.
--
-- The same folder has two other spellings: the URL git takes, and the address
-- rclone takes.
module Bit.Ssh.Target
    ( SshTarget
    , parseSshUrl
    , sshUrl
    , sshIndexGitUrl
    , sshRcloneAddress
    , sshDestination
    , sshPortArgs
    , sshRemotePath
    ) where

import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import Data.Char (digitToInt, isAscii, isAlphaNum, isControl, isDigit, isHexDigit)
import Data.List (dropWhileEnd, stripPrefix)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Word (Word8)

data SshTarget = SshTarget
    { stLogin :: String        -- ^ @host@ or @user\@host@; an IPv6 host is in brackets
    , stPort  :: Maybe String
    , stPath  :: SshPath
    } deriving (Show, Eq)

-- | A folder on the other computer.
data SshPath
    = AbsolutePath FilePath
    | HomePath FilePath        -- ^ Relative to the user's home folder (@ssh:\/\/host\/~\/path@)
    deriving (Show, Eq)

-- | Parse an address. As in git, @%XX@ in the path stands for a byte.
parseSshUrl :: String -> Either String SshTarget
parseSshUrl url = do
    rest <- maybe (Left "it doesn't start with ssh://") Right (stripPrefix "ssh://" url)
    let (authority, rawPath) = break (== '/') rest
    (login, port) <- parseAuthority authority
    path <- parsePath =<< percentDecode rawPath
    pure (SshTarget login port path)

parseAuthority :: String -> Either String (String, Maybe String)
parseAuthority authority
    | null host                         = Left "it has no host name"
    | any ((== "-") . take 1) [login, host] = Left "the user or host name starts with '-'"
    | not (all isAllowed login)         = Left "the user or host name has a character that isn't allowed"
    | otherwise = case portPart of
        ""                                                    -> Right (login, Nothing)
        (':' : port) | not (null port) && all isDigit port    -> Right (login, Just port)
        _                                                     -> Left "the part after the host name isn't a port number"
  where
    (login, portPart) = case break (== ']') authority of
        (before, ']' : after) -> (before ++ "]", after)
        _                     -> break (== ':') authority
    host = case break (== '@') login of
        (_, '@' : h) -> h
        _            -> login
    -- The login becomes a word in rclone's ssh option, so no spaces or quotes
    isAllowed c = isAscii c && (isAlphaNum c || c `elem` "@._-+[]:")

parsePath :: String -> Either String SshPath
parsePath path
    | any isControl path || '\\' `elem` path = Left "the path has a character that isn't allowed"
    | otherwise = case trimmed of
        ""              -> Left "it has no folder"
        "/~"            -> Left "it has no folder"
        '/' : '~' : '/' : rest -> case dropWhile (== '/') rest of
            ""       -> Left "it has no folder"
            relative -> Right (HomePath relative)
        '/' : '~' : _   -> Left "'~' only works for your own home folder there, as in ssh://host/~/folder"
        _               -> Right (AbsolutePath trimmed)
  where trimmed = dropWhileEnd (== '/') path

percentDecode :: String -> Either String String
percentDecode = either (const (Left "the path isn't valid UTF-8")) (Right . T.unpack)
    . decodeUtf8' . BS.pack . go . BS.unpack . encodeUtf8 . T.pack
  where
    go :: [Word8] -> [Word8]
    go (37 : a : b : rest) | Just hi <- hexDigit a, Just lo <- hexDigit b =
        (hi `shiftL` 4 .|. lo) : go rest
    go (w : rest) = w : go rest
    go [] = []
    hexDigit w =
        let c = toEnum (fromIntegral w) :: Char
        in if isHexDigit c then Just (fromIntegral (digitToInt c)) else Nothing

-- | The address as the user writes it.
sshUrl :: SshTarget -> String
sshUrl target = "ssh://" ++ stLogin target ++ maybe "" (':' :) (stPort target)
    ++ concatMap encode (urlPath (stPath target))
  where
    urlPath (AbsolutePath path) = path
    urlPath (HomePath path)     = "/~/" ++ path
    encode '%' = "%25"
    encode c   = [c]

-- | URL of the history (@.bit\/index@) of the repository there, for git.
sshIndexGitUrl :: SshTarget -> String
sshIndexGitUrl target = sshUrl target ++ "/.bit/index"

-- | The folder as an rclone address. rclone runs the given ssh command, so that
-- @~\/.ssh\/config@, keys and known hosts all apply; its own SSH client reads
-- them only in part.
sshRcloneAddress :: [String] -> SshTarget -> String
sshRcloneAddress options target =
    ":sftp,ssh=\"" ++ unwords command ++ "\",shell_type=unix:" ++ sshRemotePath target
  where command = "ssh" : options ++ sshPortArgs target ++ [sshDestination target]

-- | The user and host as the @ssh@ command takes them.
sshDestination :: SshTarget -> String
sshDestination = filter (`notElem` "[]") . stLogin

sshPortArgs :: SshTarget -> [String]
sshPortArgs = maybe [] (\port -> ["-p", port]) . stPort

-- | The folder as seen by a command run there. Commands start in the home
-- folder, so a path below it stays relative.
sshRemotePath :: SshTarget -> FilePath
sshRemotePath target = case stPath target of
    AbsolutePath path -> path
    HomePath path     -> path
