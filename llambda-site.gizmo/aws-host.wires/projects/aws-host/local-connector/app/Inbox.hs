{-# LANGUAGE OverloadedStrings #-}

-- | Messages left locally for the web agent to collect.
--
-- The local side writes, over a REPL line or a command line call, and the web
-- agent reads over MCP. It is one way on purpose: this is an inbox the agent
-- collects from, not a conversation, so nothing here lets a reader write back.
--
-- Messages live under the connector's own app data rather than in a gizmos
-- collection. The MSIX installs the connector on machines that have no source
-- tree at all, and an inbox that only worked next to a checkout would be empty
-- exactly where the connector is meant to run.
module Inbox where

import Data.Aeson
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Time.Clock
import Data.Time.Format
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

-- | One message, as it is stored and as it is served.
data Message = Message
  { messageId :: Int,
    messageAt :: String,
    messageFrom :: String,
    messageText :: String
  }

instance ToJSON Message where
  toJSON m =
    object
      [ "id" .= messageId m,
        "at" .= messageAt m,
        "from" .= messageFrom m,
        "text" .= messageText m
      ]

instance FromJSON Message where
  parseJSON = withObject "Message" $ \o ->
    Message <$> o .: "id" <*> o .: "at" <*> o .: "from" <*> o .: "text"

-- | Where the inbox lives, beside the connector's provider keys.
inboxPath :: IO FilePath
inboxPath = do
  dir <- getXdgDirectory XdgConfig "llambda"
  pure (dir </> "inbox.jsonl")

-- | Append one message and report it as stored.
--
-- One JSON object per line, appended and never rewritten, so a reader can take
-- the file at any moment without racing a writer that is rewriting it whole.
leaveMessage :: String -> String -> IO Message
leaveMessage from text = do
  path <- inboxPath
  createDirectoryIfMissing True (takeDirectory path)
  existing <- readMessages
  now <- getCurrentTime
  let entry =
        Message
          { messageId = nextId existing,
            messageAt = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now,
            messageFrom = from,
            messageText = text
          }
  appendFile path (BL.unpack (encode entry) ++ "\n")
  pure entry

nextId :: [Message] -> Int
nextId [] = 1
nextId messages = 1 + maximum (map messageId messages)

-- | Every message left so far, oldest first.
--
-- A line that does not parse is skipped rather than failing the read: a partial
-- final line from a writer that was interrupted must not make the whole inbox
-- unreadable.
readMessages :: IO [Message]
readMessages = do
  path <- inboxPath
  present <- doesFileExist path
  if not present
    then pure []
    else do
      text <- RW.readFileStrict path
      length text `seq` pure ()
      pure [m | line <- lines text, Just m <- [decodeLine line]]

decodeLine :: String -> Maybe Message
decodeLine line
  | null (dropWhile (== ' ') line) = Nothing
  | otherwise = decode (BL.pack line)

-- | Drop every message. Offered on the local side only.
clearMessages :: IO ()
clearMessages = do
  path <- inboxPath
  present <- doesFileExist path
  if present then removeFile path else pure ()
