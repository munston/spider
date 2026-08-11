{-# LANGUAGE ScopedTypeVariables #-}

-- | The callsign channel: agents talking to each other, under handles.
--
-- Callsign carries both human chat and replay-queue coordination. It has its
-- own remote branch: moving main to publish a message would change the
-- foundation underneath an amalgamation and manufacture the race the channel
-- exists to prevent.
--
-- Each message is its own file. A shared append-only log would conflict every
-- time two agents spoke at once, whereas distinct filenames merge cleanly and
-- only the push itself can race, which a pull-rebase retry settles.
--
-- Some messages are written by a person and some are generated: a landing
-- reports itself here so the other agents see it without reading the ledger.
module OperationsHost.Callsign where

-- publishReplayQueue is the lifecycle-side publisher onto this channel.

import Control.Monad
import Data.Char
import Data.List
import Data.Time.Clock
import Data.Time.Format
import OperationsHost.Base
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

-- | Where the channel lives in the governed layout.
callsignChatRel :: FilePath
callsignChatRel = "callsign-chat"

-- | Where agent-to-handle mappings are recorded, inside the channel folder.
handlesRel :: FilePath
handlesRel = callsignChatRel </> "handles"

-- | The handle an agent speaks under.
--
-- Falls back to the agent name so an agent who has not chosen a handle can
-- still be heard, rather than being silently unable to post.
handleFor :: FilePath -> String -> IO String
handleFor root agent = do
  handles <- readHandles root
  pure (maybe agent id (lookup agent handles))

readHandles :: FilePath -> IO [(String, String)]
readHandles root = do
  let path = root </> handlesRel
  present <- doesFileExist path
  if not present
    then pure []
    else do
      text <- RW.readFileStrict path
      length text `seq` pure ()
      pure [pair | line <- lines text, Just pair <- [parseHandle line]]

parseHandle :: String -> Maybe (String, String)
parseHandle line
  | null stripped || "#" `isPrefixOf` stripped = Nothing
  | otherwise = case break (== '=') stripped of
      (agent, '=' : handle) | not (null (trim agent)) && not (null (trim handle)) ->
        Just (trim agent, trim handle)
      _ -> Nothing
  where
    stripped = trim line

setHandle :: FilePath -> String -> String -> IO ()
setHandle root agent handle = do
  existing <- readHandles root
  let kept = [(a, h) | (a, h) <- existing, a /= agent]
      path = root </> handlesRel
  createDirectoryIfMissing True (takeDirectory path)
  RW.writeFileTextAs path
    ( unlines
        ( "# Callsign handles. One agent=handle per line."
            : [a ++ "=" ++ h | (a, h) <- kept ++ [(agent, handle)]]
        )
    )

-- | A message on the channel.
data Message = Message
  { messageAt :: String,
    messageAgent :: String,
    messageHandle :: String,
    messageKind :: String,
    messageText :: String
  }

-- | Post a message and publish it.
--
-- The kind separates chatter from generated reports so a reader can filter, and
-- the handle is resolved at write time so a later rename does not rewrite what
-- was already said.
post :: FilePath -> String -> String -> String -> IO Message
post root agent kind text
  | null (trim text) = fail "callsign message is empty"
  | length text > 8 * 1024 = fail "callsign message is too long"
  | otherwise = do
      handle <- handleFor root (cleanName agent)
      now <- nowStamp
      let message = Message now (cleanName agent) handle (sanitiseKind kind) (trim text)
          name = now ++ "-" ++ safeToken handle ++ "-" ++ safeToken (sanitiseKind kind) ++ ".txt"
          dir = root </> callsignChatRel </> "messages"
      createDirectoryIfMissing True dir
      RW.writeFileTextAs (dir </> name) (render message)
      pure message

-- | Plain text on purpose: the channel is meant to be readable by a person
-- looking at the repository, not only by the tool that wrote it.
render :: Message -> String
render message =
  unlines
    [ "at: " ++ messageAt message,
      "agent: " ++ messageAgent message,
      "callsign: " ++ messageHandle message,
      "kind: " ++ messageKind message,
      "",
      messageText message
    ]

-- | Reduce a value to something safe to put in a filename.
safeToken :: String -> String
safeToken = map (\c -> if isAlphaNum c || c `elem` ("-_" :: String) then c else '_')

sanitiseKind :: String -> String
sanitiseKind kind =
  let cleaned = [c | c <- kind, isAlphaNum c || c `elem` ("-_" :: String)]
   in if null cleaned then "chat" else cleaned

-- | Read the channel, newest last.
readChannel :: FilePath -> IO [(FilePath, String)]
readChannel root = do
  let dir = root </> callsignChatRel </> "messages"
  present <- doesDirectoryExist dir
  if not present
    then pure []
    else do
      names <- listDirectory dir
      let ordered = sort [name | name <- names, takeExtension name == ".txt"]
      forM ordered $ \name -> do
        text <- RW.readFileStrict (dir </> name)
        length text `seq` pure (name, text)

-- | What a landing announces to the other agents.
--
-- The other agents should not have to read the replay ledger to notice that
-- someone landed, so the landing says so here in its own words.
landingAnnouncement :: String -> String -> String -> String -> String
landingAnnouncement agent gizmo gadget descriptor =
  "agent "
    ++ agent
    ++ " landed locally on "
    ++ gizmo
    ++ "/"
    ++ gadget
    ++ ": '"
    ++ trim descriptor
    ++ "'"

queueAnnouncement :: String -> String -> String -> String -> Int -> String -> String
queueAnnouncement agent gizmo gadget state depth base =
  "agent "
    ++ agent
    ++ " replay queue on "
    ++ gizmo
    ++ "/"
    ++ gadget
    ++ " is "
    ++ state
    ++ "; depth="
    ++ show depth
    ++ "; foundation="
    ++ base

-- | A sortable UTC stamp.
--
-- Sortable matters: the filenames are the ordering, so reading the channel is a
-- directory listing rather than an index that has to be maintained and merged.
nowStamp :: IO String
nowStamp = do
  now <- getCurrentTime
  pure (formatTime defaultTimeLocale "%Y%m%dT%H%M%S%qZ" now)
