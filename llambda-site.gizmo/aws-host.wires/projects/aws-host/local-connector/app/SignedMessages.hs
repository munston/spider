{-# LANGUAGE OverloadedStrings #-}

module SignedMessages where

import qualified ConnectorIdentity as Identity
import Data.Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock
import Data.Time.Format
import System.Directory
import System.FilePath
import qualified System.IO as IO
import qualified ReadWriteAndType as RW

data SignedMessage = SignedMessage
  { signedMessageId :: Int,
    signedMessageInteraction :: String,
    signedMessageAt :: String,
    signedMessageKind :: String,
    signedMessageText :: String,
    signedMessagePublicKey :: String,
    signedMessageSignature :: String
  }

instance ToJSON SignedMessage where
  toJSON message =
    object
      [ "schema" .= ("LLAMBDA_SIGNED_MESSAGE_V1" :: String),
        "id" .= signedMessageId message,
        "interaction_id" .= signedMessageInteraction message,
        "at" .= signedMessageAt message,
        "kind" .= signedMessageKind message,
        "text" .= signedMessageText message,
        "public_key" .= signedMessagePublicKey message,
        "signature" .= signedMessageSignature message
      ]

instance FromJSON SignedMessage where
  parseJSON = withObject "SignedMessage" $ \o -> do
    schema <- o .: "schema"
    if schema /= ("LLAMBDA_SIGNED_MESSAGE_V1" :: String) then fail "unsupported signed message" else pure ()
    SignedMessage <$> o .: "id" <*> o .: "interaction_id" <*> o .: "at" <*> o .: "kind" <*> o .: "text" <*> o .: "public_key" <*> o .: "signature"

leaveActiveMessage :: String -> String -> IO (Either String SignedMessage)
leaveActiveMessage kind text = do
  identity <- Identity.activeIdentity
  case identity of
    Left problem -> pure (Left problem)
    Right configured -> leaveWith configured kind text

leaveMessageFor :: String -> String -> String -> IO (Either String SignedMessage)
leaveMessageFor interaction kind text = do
  identity <- Identity.identityFor interaction
  case identity of
    Left problem -> pure (Left problem)
    Right configured -> leaveWith configured kind text

leaveWith :: Identity.Identity -> String -> String -> IO (Either String SignedMessage)
leaveWith identity kind text
  | null text || length text > 128 * 1024 = pure (Left "signed message text is empty or too large")
  | null kind || length kind > 64 = pure (Left "invalid signed message kind")
  | otherwise = do
      existing <- readMessages
      now <- getCurrentTime
      messageId <- issueMessageId existing
      let interaction = Identity.identityInteraction identity
          at = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now
          publicKey = Identity.publicKeyText identity
          unsigned = SignedMessage messageId interaction at kind text publicKey ""
          signature = Identity.signIdentity identity (canonicalMessage unsigned)
          signed = unsigned {signedMessageSignature = signature}
      path <- messagesPath
      createDirectoryIfMissing True (takeDirectory path)
      appendJsonLine path (encode signed)
      pure (Right signed)

-- | Append one UTF-8 JSON object as a line. See Landing.appendJsonLine.
appendJsonLine :: FilePath -> BL.ByteString -> IO ()
appendJsonLine path bytes =
  IO.withFile path IO.AppendMode $ \handle -> do
    IO.hSetBinaryMode handle True
    BL.hPut handle bytes
    BL.hPut handle "\n"

canonicalMessage :: SignedMessage -> BS.ByteString
-- LLAMBDA-DESIGN:CONN-MESSAGE-CANONICAL
canonicalMessage message =
  TE.encodeUtf8 . T.pack . unlines $
    [ "LLAMBDA_CONNECTOR_MESSAGE_V1",
      signedMessageInteraction message,
      show (signedMessageId message),
      signedMessageAt message,
      signedMessageKind message,
      Identity.base64Url (TE.encodeUtf8 (T.pack (signedMessageText message)))
    ]

readMessages :: IO [SignedMessage]
readMessages = do
  path <- messagesPath
  present <- doesFileExist path
  if not present then pure [] else do
    contents <- RW.readFileStrict path
    length contents `seq` pure [message | line <- lines contents, Just message <- [decode (BL.pack line)]]

readPendingMessages :: IO [SignedMessage]
readPendingMessages = do
  messages <- readMessages
  acknowledged <- readAcknowledged
  pure [message | message <- messages, signedMessageId message `notElem` acknowledged]

readPendingMessagesFor :: String -> IO [SignedMessage]
readPendingMessagesFor interaction =
  filter ((== interaction) . signedMessageInteraction) <$> readPendingMessages

ensureLandingResult :: String -> Int -> String -> IO Bool
ensureLandingResult interaction resultId resultText = do
  messages <- readMessages
  if any (isLandingResult interaction resultId) messages
    then pure True
    else do
      outcome <- leaveMessageFor interaction "landing-result" resultText
      pure (either (const False) (const True) outcome)

landingResultAcknowledged :: String -> Int -> IO Bool
landingResultAcknowledged interaction resultId = do
  messages <- readMessages
  acknowledged <- readAcknowledged
  pure (any (\message -> isLandingResult interaction resultId message && signedMessageId message `elem` acknowledged) messages)

isLandingResult :: String -> Int -> SignedMessage -> Bool
isLandingResult interaction resultId message =
  signedMessageInteraction message == interaction
    && signedMessageKind message == "landing-result"
    && landingResultId (signedMessageText message) == Just resultId

landingResultId :: String -> Maybe Int
landingResultId text = do
  Object fields <- decode (BL.pack text)
  Number value <- KeyMap.lookup "id" fields
  pure (round value)

acknowledgeMessage :: Int -> IO Bool
acknowledgeMessage messageId = do
  messages <- readMessages
  if not (any ((== messageId) . signedMessageId) messages)
    then pure False
    else do
      acknowledged <- readAcknowledged
      if messageId `elem` acknowledged then pure True else acknowledgedPath >>= \path -> appendFile path (show messageId ++ "\n") >> pure True

readAcknowledged :: IO [Int]
readAcknowledged = do
  path <- acknowledgedPath
  createDirectoryIfMissing True (takeDirectory path)
  present <- doesFileExist path
  if not present then pure [] else do
    contents <- RW.readFileStrict path
    pure [value | line <- lines contents, [(value, "")] <- [reads line]]

-- | Issue a message id never used before on this machine.
--
-- Deriving it from the messages still on disk restarts at 1 whenever the log is
-- cleared, which lets a new message inherit an old acknowledgement and never be
-- published. The high-water mark lives in its own file and survives clearing.
issueMessageId :: [SignedMessage] -> IO Int
-- LLAMBDA-DESIGN:CONN-MESSAGE-SEQUENCE
issueMessageId existing = do
  path <- sequencePath
  createDirectoryIfMissing True (takeDirectory path)
  recorded <- readSequence path
  let issued = nextMessageId recorded existing
  RW.writeFileTextAs path (show issued ++ "\n")
  pure issued

nextMessageId :: Int -> [SignedMessage] -> Int
nextMessageId recorded existing = maximum (0 : recorded : map signedMessageId existing) + 1

readSequence :: FilePath -> IO Int
readSequence path = do
  present <- doesFileExist path
  if not present
    then pure 0
    else do
      contents <- RW.readFileStrict path
      length contents `seq` pure ()
      pure (case reads (takeWhile (/= '\n') contents) of [(value, _)] -> value; _ -> 0)

sequencePath :: IO FilePath
sequencePath = do
  dir <- getXdgDirectory XdgConfig "llambda"
  pure (dir </> "signed-messages-sequence.txt")

messagesPath :: IO FilePath
messagesPath = do
  dir <- getXdgDirectory XdgConfig "llambda"
  pure (dir </> "signed-messages.jsonl")

acknowledgedPath :: IO FilePath
acknowledgedPath = do
  dir <- getXdgDirectory XdgConfig "llambda"
  pure (dir </> "signed-messages-acknowledged.txt")