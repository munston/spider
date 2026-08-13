{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Char
import Data.List
import Data.Maybe
import qualified Data.Version as Version
import qualified Collections
import qualified ConnectorIdentity
import qualified ConnectorOrigin
import qualified DownloadWatcher
import qualified Inbox
import qualified Landing
import qualified SignedMessages
import qualified InboxMcp
import Network.Socket
import Network.Socket.ByteString
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd
import qualified Paths_local_connector

port :: ServiceName
port = "48731"

connectorVersion :: String
connectorVersion = Version.showVersion Paths_local_connector.version

data ChatRequest = ChatRequest { message :: String }

instance FromJSON ChatRequest where
  parseJSON = withObject "ChatRequest" $ \o -> ChatRequest <$> o .: "message"

data ChatResponse = ChatResponse
  { ok :: Bool
  , reply :: String
  , stages :: [String]
  , status :: String
  }

instance ToJSON ChatResponse where
  toJSON r = object ["ok" .= ok r, "reply" .= reply r, "stages" .= stages r, "status" .= status r]

data AtlasResult = AtlasResult
  { atlasOutput :: String
  , atlasVerdict :: String
  }

instance FromJSON AtlasResult where
  parseJSON = withObject "AtlasResult" $ \o ->
    AtlasResult <$> o .: "output" <*> o .: "verdict"

main :: IO ()
main = getArgs >>= dispatch

dispatch :: [String] -> IO ()
dispatch [] = DownloadWatcher.newDownloadManager >>= serveWithConsole
dispatch ["serve"] = DownloadWatcher.newDownloadManager >>= serve
dispatch ["repl"] = do
  manager <- DownloadWatcher.newDownloadManager
  bracket (forkIO (DownloadWatcher.watchDownloads manager)) killThread $ \_ -> do
    ready <- DownloadWatcher.awaitWatcherReady manager
    either (fail . ("download watcher failed to start: " ++)) (const (repl manager)) ready
dispatch ["health"] = healthValue >>= BL.putStr . encode
dispatch ["version"] = RW.putStrLn connectorVersion
dispatch ["configure", key] = configure key
dispatch ("configure" : args) =
  case configureArgs args of
    Just (provider, key) -> configureProvider provider key
    Nothing -> fail usage
-- Leaving a message is a local act. The web agent reads these over MCP and has
-- no route to write one, which is what keeps the inbox an inbox.
dispatch ("message" : rest)
  | not (null (unwords rest)) = leaveLocalMessage (unwords rest)
dispatch ["instructional", file] = leaveInstructional file
dispatch ["interaction-key", "generate", interaction] = generateInteractionKey interaction
dispatch ["interaction-key", "set", interaction, seed] = setInteractionKey interaction seed
dispatch ["interaction-key", "show", interaction] = showInteractionKey interaction
dispatch ["signed-messages"] = SignedMessages.readPendingMessages >>= BL.putStr . encode
dispatch ["inbox"] = printInbox
dispatch ["inbox", "clear"] = Inbox.clearMessages >> RW.putStrLn "inbox cleared"
-- Registering a collection is a local act at the console. A downloaded envelope
-- names a collection symbolically and can only ever reach a root that someone
-- sitting at this machine put on the allowlist first.
dispatch ["collections"] = printCollections
dispatch ["collection", "add", theId, path] = addCollection theId path
dispatch ["collection", "remove", theId] = removeCollection theId
dispatch ["collection", "resolve", theId] = resolveCollectionId theId
-- The connector drives the landing and records what came back. The browser
-- collects that record over the local listener and uploads it to the user's
-- llambda interaction; the connector itself never talks to llambda.
dispatch ["land", theId, gizmo, gadget, agent, patch] = landHere theId gizmo gadget agent patch
dispatch ["results"] = printResults
dispatch ["results", "clear"] = Landing.clearResults >> RW.putStrLn "results cleared"
dispatch _ = fail usage

usage :: String
usage =
  unlines
    [ "usage: llambda-local-connector [serve|repl|health|version|configure ...]",
      "  (no args)  start HTTP on 127.0.0.1:48731 AND the key-setup console",
      "  serve       HTTP only (keep window open for the website)",
      "  repl        interactive keys only (type serve there if needed)",
      "  version     print the exact connector package version",
      "  message T   leave message T for the web agent to collect over MCP",
      "  instructional FILE   publish one reference document to the mirror as a signed message",
      "  interaction-key generate ID       generate and activate a local Ed25519 identity",
      "  interaction-key set ID SECRET     explicitly install an agent-generated 32-byte base64url seed",
      "  interaction-key show ID           show only the public key",
      "  signed-messages                    show pending signed envelopes",
      "  inbox       show the messages left so far",
      "  inbox clear discard them",
      "  collections list the collections this machine will operate on",
      "  collection add ID PATH / remove ID / resolve ID",
      "  land ID GIZMO GADGET AGENT PATCH   land a patch into a registered collection",
      "  results     show recorded landing results",
      "  results clear discard them"
    ]

-- | Land a patch into a registered collection and record the result.
--
-- The collection is named symbolically and resolved through the allowlist. A
-- patch cannot name the tree it lands into, which is the point: the only roots
-- reachable here are ones registered locally at this console.
landHere :: String -> String -> String -> String -> FilePath -> IO ()
landHere theId gizmo gadget agent patch = do
  resolved <- Collections.resolveCollection theId
  case resolved of
    Left problem -> fail problem
    Right root -> do
      absolutePatch <- makeAbsolute patch
      entry <- Landing.landPatch theId root gizmo gadget agent absolutePatch
      RW.putStrLn (Landing.renderResult entry)

printResults :: IO ()
printResults = Landing.readResults >>= RW.putStr . Landing.renderResults

printCollections :: IO ()
printCollections = Collections.readCollections >>= RW.putStr . Collections.renderCollections

addCollection :: String -> FilePath -> IO ()
addCollection theId path = do
  outcome <- Collections.registerCollection theId path
  case outcome of
    Left problem -> fail problem
    Right entry ->
      RW.putStrLn ("registered " ++ Collections.collectionId entry ++ " -> " ++ Collections.collectionRoot entry)

removeCollection :: String -> IO ()
removeCollection theId = do
  removed <- Collections.forgetCollection theId
  RW.putStrLn (if removed then "removed " ++ theId else "no collection registered as: " ++ theId)

-- | Resolve a symbolic id the way a landing would, and show the result.
resolveCollectionId :: String -> IO ()
resolveCollectionId theId = do
  outcome <- Collections.resolveCollection theId
  case outcome of
    Left problem -> fail problem
    Right root -> RW.putStrLn root

-- | Leave a message and confirm what was stored.
leaveLocalMessage :: String -> IO ()
leaveLocalMessage text = do
  outcome <- SignedMessages.leaveActiveMessage "local-message" text
  case outcome of
    Left problem -> fail problem
    Right entry -> RW.putStrLn ("left signed message " ++ show (SignedMessages.signedMessageId entry) ++ " for interaction " ++ SignedMessages.signedMessageInteraction entry)

-- | Publish one document to the mirror as a single signed message.
--
-- Reference material an agent needs to do its job -- what a patch envelope must
-- contain, which targets exist -- cannot be asked for from the far side, since
-- the share endpoint is read-only. It has to be pushed from here, and it is
-- exactly as much a local act as leaving a message.
--
-- The document name rides in the kind rather than in the body, so the body stays
-- the raw file and an agent can select a document without parsing it. Kinds are
-- constrained to a short alphanumeric form by the interaction API, so the name
-- is reduced to fit rather than rejected for containing a dot or a space.
leaveInstructional :: FilePath -> IO ()
leaveInstructional file = do
  present <- doesFileExist file
  unless present (fail ("no such instructional: " ++ file))
  text <- RW.readFileStrict file
  length text `seq` pure ()
  when (null (trim text)) (fail ("instructional is empty: " ++ file))
  outcome <- SignedMessages.leaveActiveMessage (instructionalKind file) text
  case outcome of
    Left problem -> fail problem
    Right entry ->
      RW.putStrLn
        ( "left instructional "
            ++ show (SignedMessages.signedMessageId entry)
            ++ " as "
            ++ SignedMessages.signedMessageKind entry
            ++ " for interaction "
            ++ SignedMessages.signedMessageInteraction entry
        )

instructionalKind :: FilePath -> String
instructionalKind file =
  let slug = [if isAlphaNum c then toLower c else '-' | c <- takeBaseName file]
      trimmed = take 48 (dropWhile (== '-') slug)
   in "instructional." ++ (if null trimmed then "document" else trimmed)

generateInteractionKey :: String -> IO ()
generateInteractionKey interaction = ConnectorIdentity.generateIdentity interaction >>= printIdentityOutcome

setInteractionKey :: String -> String -> IO ()
setInteractionKey interaction seed = ConnectorIdentity.setIdentity interaction seed >>= printIdentityOutcome

showInteractionKey :: String -> IO ()
showInteractionKey interaction = ConnectorIdentity.identityFor interaction >>= printIdentityOutcome

printIdentityOutcome :: Either String ConnectorIdentity.Identity -> IO ()
printIdentityOutcome (Left problem) = fail problem
printIdentityOutcome (Right identity) = do
  RW.putStrLn ("interaction_id=" ++ ConnectorIdentity.identityInteraction identity)
  RW.putStrLn ("public_key=" ++ ConnectorIdentity.publicKeyText identity)

printInbox :: IO ()
printInbox = do
  messages <- Inbox.readMessages
  RW.putStr (InboxMcp.renderMessages messages)

replCommands :: [String]
replCommands = ["help", "version", "providers", "status", "serve", "collections", "collection", "results", "interaction-key", "message", "instructional", "inbox", "discover", "await", "clean", "nemotron", "openai", "anthropic", "gemini", "mistral", "groq", "cohere", "deepseek", "xai", "grok", "cerebras", "github", "openrouter", "cloudflare", "workers-ai", "ollama", "quit", "exit"]

-- | Installed / double-click launch: start the listener the website probes, and
-- keep a console for provider keys. Old packages that only opened a REPL were
-- invisible to chat.html's GET /health check.
serveWithConsole :: DownloadWatcher.DownloadManager -> IO ()
serveWithConsole manager = do
  RW.putStrLn "llambda local connector"
  RW.putStrLn ("version " ++ connectorVersion)
  RW.putStrLn ("Starting HTTP listener on http://127.0.0.1:" ++ port ++ " ...")
  listener <- forkIO (serveGuarded manager)
  -- Give the bind a moment so a port conflict is printed before the prompt.
  threadDelay 200000
  RW.putStrLn "If the site still cannot connect: keep this window open, then click Check again."
  RW.putStrLn "Type await to wait for the watcher's next result, discover to rescan JSON eligible in this connector session, or message TEXT to talk directly to the GPT inbox."
  RW.putStrLn "Configure keys with a provider name (e.g. nemotron). Type help or quit."
  repl manager
  killThread listener

serveGuarded :: DownloadWatcher.DownloadManager -> IO ()
serveGuarded manager = do
  outcome <- try (serve manager) :: IO (Either SomeException ())
  case outcome of
    Left err ->
      case fromException err :: Maybe AsyncException of
        Just ThreadKilled -> pure ()
        _ -> do
          let msg = "LISTENER FAILED: " ++ show err
          RW.putStrLn msg
          RW.putStrLnErr msg
          RW.putStrLn "Is another connector already using port 48731? Close it or reboot, then retry."
    Right () -> pure ()

repl :: DownloadWatcher.DownloadManager -> IO ()
repl manager = do
  oldInput <- RW.hGetBuffering RW.stdin
  oldOutput <- RW.hGetBuffering RW.stdout
  RW.hSetBuffering RW.stdin RW.NoBuffering
  RW.hSetBuffering RW.stdout RW.NoBuffering
  RW.putStrLn ("Website probes: http://127.0.0.1:" ++ port ++ "/health")
  RW.putStrLn "Type await, discover, message TEXT, providers, status, help, or quit."
  replLoop manager
  RW.hSetBuffering RW.stdin oldInput
  RW.hSetBuffering RW.stdout oldOutput

replLoop :: DownloadWatcher.DownloadManager -> IO ()
replLoop manager = do
  line <- readReplLine "llambda> "
  -- One command must never take the whole console down. Print what broke and
  -- keep the prompt alive; an escaping exception here is what made `discover`
  -- look like it crashed the connector.
  outcome <- try (replCommand manager line) :: IO (Either SomeException Bool)
  case outcome of
    Left err -> RW.putStrLn ("command failed: " ++ show err) >> replLoop manager
    Right keepGoing -> when keepGoing (replLoop manager)

-- | Run one console command. Returns True to keep the prompt open, False to quit.
replCommand :: DownloadWatcher.DownloadManager -> String -> IO Bool
replCommand manager line =
  case words line of
    [] -> pure True
    ["help"] -> replHelp >> pure True
    ["version"] -> RW.putStrLn connectorVersion >> pure True
    ["providers"] -> listProviders >> pure True
    ["status"] -> printStatus manager >> pure True
    ["serve"] -> RW.putStrLn ("already listening on http://127.0.0.1:" ++ port) >> pure True
    ["inbox"] -> printInbox >> pure True
    ["inbox", "clear"] -> Inbox.clearMessages >> RW.putStrLn "inbox cleared" >> pure True
    ["collections"] -> printCollections >> pure True
    ["collection", "add", theId, path] -> addCollection theId path >> pure True
    ["collection", "remove", theId] -> removeCollection theId >> pure True
    ["collection", "resolve", theId] -> resolveCollectionId theId >> pure True
    ["results"] -> printResults >> pure True
    ["results", "clear"] -> Landing.clearResults >> RW.putStrLn "results cleared" >> pure True
    ["discover"] -> DownloadWatcher.discoverDownloads manager >>= printDownloadAction "discovered and handled" >> pure True
    ["await"] -> RW.putStrLn "Waiting for the Downloads watcher to complete a patch..." >> DownloadWatcher.awaitDownloads manager >>= printDownloadAction "watcher completed" >> pure True
    ["clean"] -> DownloadWatcher.cleanDownloads manager >>= printDownloadAction "removed" >> pure True
    ["interaction-key", "generate", interaction] -> generateInteractionKey interaction >> pure True
    ["interaction-key", "set", interaction] -> do
      seed <- readSecretLine "32-byte base64url connector seed: "
      setInteractionKey interaction seed
      pure True
    ["interaction-key", "show", interaction] -> showInteractionKey interaction >> pure True
    -- Take the message from the raw line, not from `words`, so spacing inside
    -- the text survives the round trip to the agent that reads it.
    ("message" : _ : _) -> leaveLocalMessage (dropCommandWord line) >> pure True
    ["quit"] -> RW.putStrLn "bye" >> pure False
    ["exit"] -> RW.putStrLn "bye" >> pure False
    [provider] | isProviderName provider -> configureProviderInteractive provider >> pure True
    cmd : _ -> RW.putStrLn ("unknown command: " ++ cmd) >> pure True

printDownloadAction :: String -> [FilePath] -> IO ()
printDownloadAction action paths =
  if null paths
    then RW.putStrLn "No eligible .json patch files found for this connector session."
    else RW.putStrLn (action ++ " " ++ show (length paths) ++ " file(s): " ++ intercalate ", " (map takeFileName paths))

-- | Everything after the first word of a REPL line, with its spacing intact.
dropCommandWord :: String -> String
dropCommandWord = dropWhile (== ' ') . dropWhile (/= ' ') . dropWhile (== ' ')

replHelp :: IO ()
replHelp = do
  RW.putStrLn ("version    show the exact connector package version (currently " ++ connectorVersion ++ ")")
  RW.putStrLn "providers  list BYOK providers"
  RW.putStrLn "<provider> set a provider key, for example nemotron or openai"
  RW.putStrLn "status     show connector status"
  RW.putStrLn "collections list registered local collections"
  RW.putStrLn "collection add ID PATH / remove ID / resolve ID"
  RW.putStrLn "interaction-key generate ID / set ID / show ID"
  RW.putStrLn "message TEXT  send a signed message directly to the active GPT interaction inbox"
  RW.putStrLn "discover   rescan eligible .json envelopes from this connector session"
  RW.putStrLn "await      wait for the existing Downloads watcher to publish a result"
  RW.putStrLn "clean      remove only .json files directly inside Downloads"
  RW.putStrLn "results    show landing and compilation reports"
  RW.putStrLn "quit       close the launcher"

listProviders :: IO ()
listProviders = do
  active <- activeProvider
  configured <- configuredProviders
  mapM_ (RW.putStrLn . renderProvider active configured) (knownProviders configured)

printStatus :: DownloadWatcher.DownloadManager -> IO ()
printStatus manager = do
  healthValueFor (Just manager) >>= BL.putStr . encode
  RW.putStrLn ""

configureProviderInteractive :: String -> IO ()
configureProviderInteractive provider = do
  if normaliseProvider provider == "ollama"
    then activateProvider provider >> RW.putStrLn "ollama selected for llambda local connector"
    else do
      key <- readSecretLine (provider ++ " API key: ")
      if null (trim key)
        then RW.putStrLn (provider ++ " key unchanged.")
        else do
          configureProvider provider key
          configureProviderExtras provider

readReplLine :: String -> IO String
readReplLine prompt = do
  RW.putStr prompt
  RW.hFlushStdout
  go []
  where
    go chars = do
      input <- try RW.getChar :: IO (Either SomeException Char)
      case input of
        Left _ -> end (reverse "quit")
        Right c -> case c of
          '\r' -> end chars
          '\n' -> end chars
          '\t' -> complete chars >>= go
          '\b' -> backspace chars >>= go
          '\DEL' -> backspace chars >>= go
          _ -> do
            RW.putChar c
            RW.hFlushStdout
            go (c : chars)
    end chars = do
      RW.putStrLn ""
      pure (reverse chars)

complete :: String -> IO String
complete reversed = do
  let current = reverse reversed
      matches = filter (current `isPrefixOf`) replCommands
  case matches of
    [match] | length match > length current -> do
      let suffix = drop (length current) match
      RW.putStr suffix
      RW.hFlushStdout
      pure (reverse match)
    [] -> pure reversed
    _ -> do
      RW.putStrLn ""
      RW.putStrLn (unwords matches)
      RW.putStr "llambda> "
      RW.putStr current
      RW.hFlushStdout
      pure reversed

backspace :: String -> IO String
backspace [] = pure []
backspace (_ : rest) = do
  RW.putStr "\b \b"
  RW.hFlushStdout
  pure rest

readSecretLine :: String -> IO String
readSecretLine prompt = do
  oldEcho <- hGetEcho stdin
  RW.putStr prompt
  RW.hFlushStdout
  hSetEcho stdin False
  line <- RW.getLine
  hSetEcho stdin oldEcho
  RW.putStrLn ""
  pure line

configureArgs :: [String] -> Maybe (String, String)
configureArgs ["--api-key", key] = Just ("nemotron", key)
configureArgs ["--provider", provider, "--api-key", key] | isProviderName provider = Just (provider, key)
configureArgs [providerFlag, "--api-key", key]
  | providerPrefix `isPrefixOf` providerFlag =
      let provider = drop (length providerPrefix) providerFlag
       in if isProviderName provider then Just (provider, key) else Nothing
configureArgs [provider, key] | isProviderName provider = Just (provider, key)
configureArgs _ = Nothing

providerPrefix :: String
providerPrefix = "--provider="

configure :: String -> IO ()
configure = configureProvider "nemotron"

configureProvider :: String -> String -> IO ()
configureProvider rawProvider key = do
  let provider = canonicalProviderName rawProvider
  dir <- configDirectory
  providerDir <- providerDirectory
  createDirectoryIfMissing True dir
  createDirectoryIfMissing True providerDir
  RW.writeFileTextAs (providerKeyPath providerDir provider) (key ++ "\n")
  RW.writeFileTextAs (activeProviderPath dir) (provider ++ "\n")
  if provider == "nemotron"
    then RW.writeFileTextAs (dir </> "nvidia-api-key.local.txt") (key ++ "\n")
    else pure ()
  RW.putStrLn (provider ++ " API key configured for llambda local connector")

activateProvider :: String -> IO ()
activateProvider rawProvider = do
  let provider = canonicalProviderName rawProvider
  dir <- configDirectory
  createDirectoryIfMissing True dir
  RW.writeFileTextAs (activeProviderPath dir) (provider ++ "\n")

configureProviderExtras :: String -> IO ()
configureProviderExtras rawProvider =
  case canonicalProviderName rawProvider of
    "cloudflare" -> promptProviderSetting "cloudflare" "account-id" "Cloudflare account id"
    _ -> pure ()

promptProviderSetting :: String -> String -> String -> IO ()
promptProviderSetting provider setting prompt = do
  value <- readSettingLine (prompt ++ " (blank to skip): ")
  if null (trim value)
    then pure ()
    else writeProviderSetting provider setting value

readSettingLine :: String -> IO String
readSettingLine prompt = do
  RW.putStr prompt
  RW.hFlushStdout
  RW.getLine

writeProviderSetting :: String -> String -> String -> IO ()
writeProviderSetting rawProvider setting value = do
  providerDir <- providerDirectory
  createDirectoryIfMissing True providerDir
  RW.writeFileTextAs (providerDir </> normaliseProvider rawProvider ++ "." ++ setting) (value ++ "\n")

serve :: DownloadWatcher.DownloadManager -> IO ()
serve manager =
  bracket (forkIO (DownloadWatcher.watchDownloads manager)) killThread $ \_ ->
    do
      ready <- DownloadWatcher.awaitWatcherReady manager
      either (fail . ("download watcher failed to start: " ++)) (const (serveReady manager)) ready

serveReady :: DownloadWatcher.DownloadManager -> IO ()
serveReady manager = withSocketsDo $ do
  addr <- resolve
  bracketSocket addr $ \sock -> do
    RW.putStrLn "llambda local connector HTTP server"
    RW.putStrLn "listening on http://127.0.0.1:48731"
    RW.putStrLn "Keep this window open while using chat/monitor on llambda.net."
    RW.putStrLn "The site checks GET /health on this port."
    RW.putStrLn "For interactive API key setup: llambda-local-connector repl"
    RW.putStrLn "Press Ctrl+C to stop."
    forever $ do
      (conn, _) <- accept sock
      void $ forkFinally (handleConnection manager conn) (const (close conn))

resolve :: IO AddrInfo
resolve = do
  let hints = defaultHints { addrFlags = [AI_PASSIVE], addrSocketType = Stream, addrFamily = AF_INET }
  head <$> getAddrInfo (Just hints) (Just "127.0.0.1") (Just port)

bracketSocket :: AddrInfo -> (Socket -> IO a) -> IO a
bracketSocket addr action = do
  sock <- socket (addrFamily addr) (addrSocketType addr) (addrProtocol addr)
  setSocketOption sock ReuseAddr 1
  bind sock (addrAddress addr)
  listen sock 16
  result <- action sock
  close sock
  pure result

handleConnection :: DownloadWatcher.DownloadManager -> Socket -> IO ()
handleConnection manager conn = do
  request <- receiveRequest conn
  case request of
    Nothing -> sendJson conn 400 Nothing (object ["ok" .= False, "error" .= ("invalid request" :: String)])
    Just (method, path, headers, body) -> route manager conn method path headers body

route :: DownloadWatcher.DownloadManager -> Socket -> B8.ByteString -> B8.ByteString -> [(B8.ByteString, B8.ByteString)] -> BS.ByteString -> IO ()
route _ conn "OPTIONS" _ headers _ =
  case ConnectorOrigin.allowedOrigin headers of
    Nothing -> sendJson conn 403 Nothing (object ["ok" .= False, "error" .= ("origin refused" :: String)])
    origin -> sendEmpty conn 204 origin
route manager conn "GET" "/health" headers _ = healthValueFor (Just manager) >>= sendJson conn 200 (ConnectorOrigin.allowedOrigin headers)
-- LLAMBDA-DESIGN:CONN-ORIGIN-GATE
route _ conn method path headers _
  | not (ConnectorOrigin.originAuthorized method path headers) =
      sendJson conn 403 Nothing (object ["ok" .= False, "error" .= ("origin refused" :: String)])
route _ conn "POST" "/chat" headers body = do
  result <- case decodeStrict' body of
    Nothing -> pure (ChatResponse False "Invalid chat request." [] "Request failed")
    Just request -> runChat request
  sendJson conn (if ok result then 200 else 500) (ConnectorOrigin.allowedOrigin headers) result
route manager conn "POST" "/interaction-authorizations" headers body =
  case ConnectorOrigin.allowedOrigin headers of
    Nothing -> sendJson conn 403 Nothing (object ["ok" .= False, "error" .= ("origin refused" :: String)])
    Just origin -> do
      outcome <- DownloadWatcher.registerAuthorizationBody body
      case outcome of
        Left problem -> sendJson conn 400 (Just origin) (object ["ok" .= False, "error" .= problem])
        Right () -> do
          -- A new share token may unblock envelopes already sitting in Downloads.
          -- Re-scan now so the author does not have to type `discover` or rename
          -- the file after Enable ChatGPT access registers the token.
          handled <- DownloadWatcher.discoverDownloads manager
          unless (null handled) $
            RW.putStrLn ("authorization registered; reprocessed " ++ show (length handled) ++ " download(s)")
          -- Adopt the interaction the browser just named. Until this happened
          -- the connector signed under whatever identity a console command had
          -- last made active, which need not be the account's interaction at
          -- all, and the server rejects any message whose interaction_id does
          -- not match. Adoption is reported rather than assumed: the public key
          -- comes back so the page can register it without a second round trip.
          adopted <- DownloadWatcher.authorizedInteractionBody body
          case adopted of
            Nothing -> sendJson conn 200 (Just origin) (object ["ok" .= True, "downloads_reprocessed" .= length handled])
            Just interaction -> do
              identity <- ConnectorIdentity.adoptInteraction interaction
              case identity of
                Left problem ->
                  sendJson conn 200 (Just origin) (object ["ok" .= True, "adopted" .= False, "error" .= problem, "downloads_reprocessed" .= length handled])
                Right configured ->
                  sendJson
                    conn
                    200
                    (Just origin)
                    ( object
                        [ "ok" .= True,
                          "adopted" .= True,
                          "interaction_id" .= interaction,
                          "public_key" .= ConnectorIdentity.publicKeyText configured,
                          "downloads_reprocessed" .= length handled
                        ]
                    )
-- What the browser uploads to the user's llambda interaction. This is the only
-- way a landing result leaves the machine: the page fetches it from here and
-- posts it to llambda under the user's authenticated session, so the connector
-- needs no credentials and no outbound reach of its own.
route _ conn "GET" "/results" headers _ = do
  results <- Landing.readPendingResults
  forM_ results $ \result ->
    Landing.progress
      (Landing.resultPatch result)
      "browser-collect"
      ("result=" ++ show (Landing.resultId result) ++ " handed to llambda.net")
  sendJson conn 200 (ConnectorOrigin.allowedOrigin headers) (object ["ok" .= True, "results" .= results])
route _ conn "GET" "/messages" headers _ = do
  messages <- SignedMessages.readPendingMessages
  sendJson conn 200 (ConnectorOrigin.allowedOrigin headers) (object ["ok" .= True, "messages" .= messages])
route _ conn "GET" path headers _
  | Just interaction <- messageInteractionId path = do
      messages <- SignedMessages.readPendingMessagesFor interaction
      sendJson conn 200 (allowedOrigin headers) (object ["ok" .= True, "messages" .= messages])
route _ conn "GET" path headers _
  | Just interaction <- interactionKeyId path = do
      identity <- ConnectorIdentity.identityFor interaction
      case identity of
        Left problem -> sendJson conn 404 (allowedOrigin headers) (object ["ok" .= False, "error" .= problem])
        Right configured -> sendJson conn 200 (allowedOrigin headers) (object ["ok" .= True, "interaction_id" .= interaction, "public_key" .= ConnectorIdentity.publicKeyText configured])
route _ conn "POST" path headers _
  | Just theId <- resultAckId path = do
      acknowledged <- Landing.acknowledgeResult theId
      when acknowledged $ do
        results <- Landing.readResults
        let patchId =
              case [Landing.resultPatch result | result <- results, Landing.resultId result == theId] of
                (value : _) -> value
                [] -> Nothing
        Landing.progress patchId "browser-ack" ("result=" ++ show theId ++ " uploaded and acknowledged")
      sendJson conn (if acknowledged then 200 else 404) (allowedOrigin headers) (object ["ok" .= acknowledged, "result_id" .= theId])
  | Just theId <- messageAckId path = do
      acknowledged <- SignedMessages.acknowledgeMessage theId
      sendJson conn (if acknowledged then 200 else 404) (allowedOrigin headers) (object ["ok" .= acknowledged, "message_id" .= theId])
-- The inbox the web agent collects from, spoken as MCP JSON-RPC over the same
-- local listener the site already uses. A notification carries no id and takes
-- no reply, which is answered with 204 rather than an empty JSON body.
route _ conn "POST" "/mcp" headers body =
  case decodeStrict' body of
    Nothing ->
      sendJson conn 400 (allowedOrigin headers) (InboxMcp.rpcError Null (-32700) "parse error")
    Just request -> do
      rpcReply <- InboxMcp.handleRpc request
      case rpcReply of
        Nothing -> sendEmpty conn 204 (allowedOrigin headers)
        Just value -> sendJson conn 200 (allowedOrigin headers) value
route _ conn "GET" "/commands" headers _ =
  sendJson
    conn
    200
    (allowedOrigin headers)
    ( object
        [ "ok" .= True
        , "product" .= ("atlas-token-broker" :: String)
        , "commands" .= (["configure provider keys via connector console"] :: [String])
        , "note" .= ("Gremlins/Dexter/agent REPL is not vendored in this product." :: String)
        ]
    )
route _ conn "POST" "/repl" headers _ =
  sendJson
    conn
    410
    (allowedOrigin headers)
    ( object
        [ "ok" .= False
        , "error" .= ("repl-removed" :: String)
        , "note" .= ("Product is Atlas token broker only; no gremlins REPL." :: String)
        ]
    )
route _ conn "GET" path headers _
  | "/world/" `B8.isPrefixOf` path =
      sendJson
        conn
        410
        (allowedOrigin headers)
        ( object
            [ "ok" .= False
            , "error" .= ("world-removed" :: String)
            , "note" .= ("Universe periphery is not part of the token-broker product." :: String)
            ]
        )
  | path == "/save-token/status" || path == "/save/export" || path == "/save/import" =
      sendJson
        conn
        410
        (allowedOrigin headers)
        ( object
            [ "ok" .= False
            , "error" .= ("save-removed" :: String)
            , "note" .= ("Sealed gremlins saves are not part of the token-broker product." :: String)
            ]
        )
  | path == "/atlas/monitor" =
      atlasMonitorValue [] >>= sendJson conn 200 (allowedOrigin headers)
  | "/atlas/monitor-tail" `B8.isPrefixOf` path =
      atlasMonitorValue (monitorTailArgs path) >>= sendJson conn 200 (allowedOrigin headers)
  | "/atlas/monitor-job/" `B8.isPrefixOf` path =
      atlasMonitorValue (monitorJobArgs path) >>= sendJson conn 200 (allowedOrigin headers)
route _ conn "POST" path headers _
  | path == "/save-token/provision" || path == "/save/export" || path == "/save/import" =
      sendJson
        conn
        410
        (allowedOrigin headers)
        ( object
            [ "ok" .= False
            , "error" .= ("save-removed" :: String)
            , "note" .= ("Sealed gremlins saves are not part of the token-broker product." :: String)
            ]
        )
route _ conn _ _ headers _ = sendJson conn 404 (allowedOrigin headers) (object ["ok" .= False, "error" .= ("not found" :: String)])

healthValue :: IO Value
healthValue = healthValueFor Nothing

healthValueFor :: Maybe DownloadWatcher.DownloadManager -> IO Value
healthValueFor manager = do
  active <- activeProvider
  configured <- providerConfigured
  allConfigured <- configuredProviders
  micron <- siblingExists "llambda-micron"
  atlas <- siblingExists "atlas"
  nemotron <- siblingExists "nemotron"
  watcher <- traverse DownloadWatcher.awaitWatcherReady manager
  let missing = [name | (name, present) <- packageSiblings micron, not present]
      watcherOk = case watcher of
        Nothing -> True
        Just (Right _) -> True
        Just (Left _) -> False
      -- OverloadedStrings otherwise leaves the payload literal ambiguous
      -- between aeson's Key and Value instances.
      watcherStatus :: String
      watcherStatus = case watcher of
        Nothing -> "not-started"
        Just (Right _) -> "ready"
        Just (Left _) -> "failed"
      watchedDirectory = case watcher of
        Just (Right path) -> Just path
        _ -> Nothing
  pure $ object
    [ "ok" .= watcherOk
    , "runtime" .= ("llambda-local-connector" :: String)
    , "version" .= connectorVersion
    , "product" .= ("llambda-patch-connector" :: String)
    , "chatAdapter" .= ("atlas llm-chat token broker" :: String)
    , "activeProvider" .= active
    , "configuredProviders" .= allConfigured
    , "providerConfigured" .= configured
    , "nemotronConfigured" .= ("nemotron" `elem` allConfigured)
    , "packageComplete" .= null missing
    , "missingSiblings" .= missing
    , "micronAvailable" .= micron
    , "atlasAvailable" .= atlas
    , "nemotronAvailable" .= nemotron
    , "providerBridgeAvailable" .= atlas
    , "downloadsWatcher" .= watcherStatus
    , "downloadsDirectory" .= watchedDirectory
    , "vendored" .= (["llambda-micron"] :: [String])
    , "optionalChatSiblings" .= (["atlas", "nemotron"] :: [String])
    , "notVendored" .= (["dexter", "gremlins", "llambda-agent", "batman", "llambda-foundation"] :: [String])
    , "atlasMonitorRoutes"
        .= (["/atlas/monitor", "/atlas/monitor-tail", "/atlas/monitor-tail/<n>", "/atlas/monitor-job/<job-id>"] :: [String])
    ]

-- | Proxy Atlas monitor routes. Atlas resolves its mailbox from its own
-- executable path (sibling of this connector in the MSIX package).
atlasMonitorValue :: [String] -> IO Value
atlasMonitorValue args = do
  out <- runAtlasCommand args
  pure $ case out of
    Left err ->
      object
        [ "ok" .= False
        , "error" .= err
        , "args" .= args
        ]
    Right text ->
      object
        [ "ok" .= True
        , "args" .= args
        , "text" .= text
        , "lines" .= lines text
        ]

monitorTailArgs :: B8.ByteString -> [String]
monitorTailArgs path =
  let rest = B8.unpack (B8.drop (B8.length "/atlas/monitor-tail") path)
      n = dropWhile (== '/') rest
   in if null n
        then ["monitor-tail", "20"]
        else ["monitor-tail", n]

monitorJobArgs :: B8.ByteString -> [String]
monitorJobArgs path =
  let jid = dropWhile (== '/') (B8.unpack (B8.drop (B8.length "/atlas/monitor-job") path))
   in if null jid then ["monitor-job"] else ["monitor-job", jid]

runAtlasCommand :: [String] -> IO (Either String String)
runAtlasCommand args = do
  atlas <- siblingProgram "atlas"
  case atlas of
    Nothing -> pure (Left "atlas.exe is missing from the connector package.")
    Just atlasExe -> do
      outcome <-
        try
          ( Cmd.readCreateProcessWithExitCode
              (Cmd.inDirectory (takeDirectory atlasExe) (Cmd.proc atlasExe args))
              ""
          ) ::
          IO (Either SomeException (ExitCode, String, String))
      pure $ case outcome of
        Left err -> Left (show err)
        Right (code, out, err) ->
          case code of
            ExitSuccess -> Right (trim out)
            _ -> Left (trim (if null err then out else err))

runChat :: ChatRequest -> IO ChatResponse
runChat request = do
  active <- activeProvider
  configured <- providerConfigured
  if not configured
    then pure (ChatResponse False ("Configure a " ++ active ++ " API key in the llambda local connector.") [] "Provider not configured")
    else runAtlasBrokerChat request

-- | Product chat is Atlas token broker only: submit llm-chat, auto-work, collect.
-- No Dexter, no gremlins postal, no shop-floor charge.
--
-- Do not stamp provider: into the charge. llm-chat is BrokerOp Nothing, so Atlas
-- runs intelligence-based assessment (estimateJobsWorkload) and applies the
-- selected backend via applyBrokerSelections. work --once skips that path;
-- work --auto is what engages it. A forced provider line would also set
-- jobNeedsProviderAssessment to false and fall back to manual dispatch.
runAtlasBrokerChat :: ChatRequest -> IO ChatResponse
runAtlasBrokerChat request = do
  let prompt = trim (message request)
  if null prompt
    then pure (ChatResponse False "Empty message." [] "Request failed")
    else do
      let charge = brokerCharge
      submitted <- runAtlasCommand ["submit-job", "llm-chat/1", "raw/1", "any/1", "1", charge, prompt]
      case submitted of
        Left err -> pure (ChatResponse False err [] "Request failed")
        Right submitText ->
          case parseSubmittedJob submitText of
            Nothing ->
              pure
                ( ChatResponse
                    False
                    ("Atlas did not accept the job: " ++ take 400 submitText)
                    []
                    "Request failed"
                )
            Just jobId -> do
              _ <- runAtlasCommand ["work", "--auto"]
              collected <- runAtlasCommand ["collect", jobId]
              pure (renderAtlasCollect collected)

brokerCharge :: String
brokerCharge =
  unlines
    [ "product: atlas-token-broker",
      "You are a helpful product assistant for llambda.",
      "Answer plainly and briefly.",
      "Do not invent internal agent systems, shops, job boards, or universe mechanics."
    ]

parseSubmittedJob :: String -> Maybe String
parseSubmittedJob raw =
  let line =
        case [l | l <- lines raw, "submitted job-" `isInfixOf` l] of
          (l : _) -> trim l
          [] -> trim raw
   in case words line of
        ["submitted", jobId] -> Just jobId
        _ ->
          case [w | w <- words line, "job-" `isPrefixOf` w] of
            (j : _) -> Just j
            [] -> Nothing

renderAtlasCollect :: Either String String -> ChatResponse
renderAtlasCollect (Left err) = ChatResponse False err [] "Request failed"
renderAtlasCollect (Right raw) =
  case decodeStrict' (B8.pack raw) of
    Just result
      | "Success" `isPrefixOf` atlasVerdict result ->
          ChatResponse True (trim (atlasOutput result)) [] "Ready"
      | otherwise ->
          ChatResponse False (renderAtlasFailure result) [] "Request failed"
    Nothing ->
      -- Collect sometimes returns multi-line text rather than pure JSON.
      if null (trim raw)
        then ChatResponse False "Empty Atlas collect result." [] "Request failed"
        else ChatResponse True (trim raw) [] "Ready"

renderAtlasFailure :: AtlasResult -> String
renderAtlasFailure result
  | not (null (trim (atlasOutput result))) = trim (atlasOutput result)
  | "Escape" `isPrefixOf` atlasVerdict result = dropFailurePrefix (atlasVerdict result)
  | otherwise = atlasVerdict result

dropFailurePrefix :: String -> String
dropFailurePrefix verdict =
  trim $
    case dropWhile (/= ':') verdict of
      ':' : rest -> rest
      _ -> verdict



providerConfigured :: IO Bool
providerConfigured = do
  active <- activeProvider
  if active == "ollama"
    then pure True
    else providerHasKey active

providerHasKey :: String -> IO Bool
providerHasKey provider = do
  providerDir <- providerDirectory
  dir <- configDirectory
  generic <- doesFileExist (providerKeyPath providerDir provider)
  legacy <- if provider == "nemotron" then doesFileExist (dir </> "nvidia-api-key.local.txt") else pure False
  pure (generic || legacy)

activeProvider :: IO String
activeProvider = do
  dir <- configDirectory
  let path = activeProviderPath dir
  exists <- doesFileExist path
  if exists
    then do
      raw <- RW.readFileStrict path
      pure (canonicalProviderName (trim raw))
    else pure "nemotron"

configuredProviders :: IO [String]
configuredProviders = do
  providerDir <- providerDirectory
  exists <- doesDirectoryExist providerDir
  generic <-
    if exists
      then do
        names <- listDirectory providerDir
        pure [normaliseProvider (takeBaseName name) | name <- names, ".key" `isSuffixOf` name]
      else pure []
  nemotronLegacy <- providerHasKey "nemotron"
  pure (unique (generic ++ if nemotronLegacy then ["nemotron"] else []))

knownProviders :: [String] -> [String]
knownProviders configured = unique (configured ++ filter isProviderName replCommands)

renderProvider :: String -> [String] -> String -> String
renderProvider active configured provider =
  provider ++ activeMark ++ "  " ++ providerStatus
  where
    activeMark = if provider == active then " *" else ""
    providerStatus
      | provider == "ollama" = "local"
      | provider `elem` configured = "configured"
      | otherwise = "not configured"

providerDirectory :: IO FilePath
providerDirectory = do
  dir <- configDirectory
  pure (dir </> "providers")

providerKeyPath :: FilePath -> String -> FilePath
providerKeyPath dir provider = dir </> normaliseProvider provider ++ ".key"

activeProviderPath :: FilePath -> FilePath
activeProviderPath dir = dir </> "active-provider.txt"

normaliseProvider :: String -> String
normaliseProvider = map toLower . trim

canonicalProviderName :: String -> String
canonicalProviderName raw =
  case normaliseProvider raw of
    "claude" -> "anthropic"
    "google" -> "gemini"
    "grok" -> "xai"
    "github-models" -> "github"
    "workers-ai" -> "cloudflare"
    provider -> provider

isProviderName :: String -> Bool
isProviderName raw =
  let provider = normaliseProvider raw
   in not (null provider) && all providerChar provider && not (provider `elem` ["help", "providers", "status", "serve", "quit", "exit"])
  where
    providerChar c = isAlphaNum c || c `elem` ['-', '_']

unique :: Eq a => [a] -> [a]
unique = go []
  where
    go seen [] = reverse seen
    go seen (x : xs)
      | x `elem` seen = go seen xs
      | otherwise = go (x : seen) xs

configDirectory :: IO FilePath
configDirectory = getXdgDirectory XdgConfig "llambda"

-- | Required compiler-connector package siblings. Atlas and Nemotron remain
-- optional chat capabilities: BYOK configuration stays available, but their
-- absence cannot make the patch connector's deliberately minimal MSIX look
-- incomplete.
packageSiblings :: Bool -> [(String, Bool)]
packageSiblings micron = [("llambda-micron", micron)]

siblingProgram :: String -> IO (Maybe FilePath)
siblingProgram name = do
  exe <- getExecutablePath
  let path = takeDirectory exe </> name ++ ".exe"
  exists <- doesFileExist path
  pure (if exists then Just path else Nothing)

siblingExists :: String -> IO Bool
siblingExists name = do
  found <- siblingProgram name
  pure (maybe False (const True) found)

receiveRequest :: Socket -> IO (Maybe (B8.ByteString, B8.ByteString, [(B8.ByteString, B8.ByteString)], BS.ByteString))
receiveRequest conn = gather BS.empty
  where
    gather acc = do
      chunk <- recv conn 8192
      if BS.null chunk
        then pure Nothing
        else do
          let allBytes = acc <> chunk
          case splitHeaders allBytes of
            Nothing -> gather allBytes
            Just (headBytes, body0) -> do
              let ls = B8.split '\n' (stripCR headBytes)
              case ls of
                [] -> pure Nothing
                requestLine : headerLines -> do
                  let parts = B8.words requestLine
                      headers = mapMaybeHeader headerLines
                      contentLength = readLength headers
                  body <- receiveBody conn contentLength body0
                  pure $ case parts of
                    method : path : _ -> Just (method, path, headers, body)
                    _ -> Nothing

splitHeaders :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
splitHeaders bytes = do
  index <- findSubsequence "\r\n\r\n" bytes
  pure (BS.take index bytes, BS.drop (index + 4) bytes)

findSubsequence :: BS.ByteString -> BS.ByteString -> Maybe Int
findSubsequence needle haystack = find (\i -> needle `BS.isPrefixOf` BS.drop i haystack) [0 .. BS.length haystack - BS.length needle]

stripCR :: BS.ByteString -> BS.ByteString
stripCR = BS.filter (/= 13)

mapMaybeHeader :: [B8.ByteString] -> [(B8.ByteString, B8.ByteString)]
mapMaybeHeader = foldr add []
  where
    add line acc = case B8.break (== ':') line of
      (name, value) | not (B8.null value) -> (B8.map toLower name, B8.dropWhile (== ' ') (B8.drop 1 value)) : acc
      _ -> acc

readLength :: [(B8.ByteString, B8.ByteString)] -> Int
readLength headers = fromMaybe 0 $ do
  raw <- lookup "content-length" headers
  fst <$> B8.readInt raw

receiveBody :: Socket -> Int -> BS.ByteString -> IO BS.ByteString
receiveBody conn expected initial
  | BS.length initial >= expected = pure (BS.take expected initial)
  | otherwise = do
      more <- recv conn (expected - BS.length initial)
      if BS.null more then pure initial else receiveBody conn expected (initial <> more)

allowedOrigin :: [(B8.ByteString, B8.ByteString)] -> Maybe B8.ByteString
allowedOrigin headers = do
  origin <- lookup "origin" headers
  if originAllowed origin
    then Just origin
    else Nothing

originAllowed :: B8.ByteString -> Bool
originAllowed origin =
  origin == "https://llambda.net"
    || origin == "https://www.llambda.net"
    || origin == "http://localhost:8788"
    || origin == "http://127.0.0.1:8788"
    || ".llambda.pages.dev" `B8.isSuffixOf` origin
    || ".llambda.net" `B8.isSuffixOf` origin

resultAckId :: B8.ByteString -> Maybe Int
resultAckId path = do
  rest <- B8.stripPrefix "/results/" path
  raw <- B8.stripSuffix "/ack" rest
  case B8.readInt raw of
    Just (theId, trailing) | theId > 0 && B8.null trailing -> Just theId
    _ -> Nothing

messageAckId :: B8.ByteString -> Maybe Int
messageAckId path = do
  rest <- B8.stripPrefix "/messages/" path
  raw <- B8.stripSuffix "/ack" rest
  case B8.readInt raw of
    Just (theId, trailing) | theId > 0 && B8.null trailing -> Just theId
    _ -> Nothing

interactionKeyId :: B8.ByteString -> Maybe String
interactionKeyId path = do
  raw <- B8.stripPrefix "/interaction-key?interaction_id=" path
  let value = B8.unpack raw
  if ConnectorIdentity.validInteraction value then Just value else Nothing

messageInteractionId :: B8.ByteString -> Maybe String
messageInteractionId path = do
  raw <- B8.stripPrefix "/messages?interaction_id=" path
  let value = B8.unpack raw
  if ConnectorIdentity.validInteraction value then Just value else Nothing

sendJson :: ToJSON a => Socket -> Int -> Maybe B8.ByteString -> a -> IO ()
sendJson conn code origin value = do
  let body = BL.toStrict (encode value)
  sendAll conn (responseHead code origin "application/json; charset=utf-8" (BS.length body) <> body)

sendEmpty :: Socket -> Int -> Maybe B8.ByteString -> IO ()
sendEmpty conn code origin = sendAll conn (responseHead code origin "text/plain" 0)

responseHead :: Int -> Maybe B8.ByteString -> B8.ByteString -> Int -> BS.ByteString
responseHead code origin contentType contentLength = B8.concat
  [ "HTTP/1.1 ", B8.pack (show code), " ", statusText code, "\r\n"
  , "Content-Type: ", contentType, "\r\n"
  , "Content-Length: ", B8.pack (show contentLength), "\r\n"
  , "Connection: close\r\n"
  , cors origin
  , "\r\n"
  ]

cors :: Maybe B8.ByteString -> B8.ByteString
cors Nothing = ""
cors (Just origin) = B8.concat
  [ "Access-Control-Allow-Origin: ", origin, "\r\n"
  , "Access-Control-Allow-Methods: GET, POST, OPTIONS\r\n"
  , "Access-Control-Allow-Headers: Content-Type, Authorization, Access-Control-Request-Private-Network\r\n"
  -- Chrome Private Network Access: HTTPS pages (llambda.net) probing localhost.
  , "Access-Control-Allow-Private-Network: true\r\n"
  , "Vary: Origin\r\n"
  ]

statusText :: Int -> B8.ByteString
statusText 200 = "OK"
statusText 204 = "No Content"
statusText 400 = "Bad Request"
statusText 401 = "Unauthorized"
statusText 403 = "Forbidden"
statusText 404 = "Not Found"
statusText 410 = "Gone"
statusText _ = "Internal Server Error"

trim :: String -> String
trim = reverse . dropWhile (`elem` ['\r', '\n', ' ', '\t']) . reverse . dropWhile (`elem` ['\r', '\n', ' ', '\t'])
