{-# LANGUAGE OverloadedStrings #-}

module DownloadWatcher where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Aeson
import Data.Aeson.Types
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as BS
import qualified Data.ByteArray as BA
import qualified Data.ByteString.Lazy as BL
import Data.Char
import Data.List
import qualified Data.Map.Strict as Map
import Data.Time.Clock
import Data.Time.Format
import qualified Collections
import qualified Landing
import qualified SignedMessages
import System.Directory
import System.Environment
import System.FilePath
import qualified ReadWriteAndType as RW

data Target = Target String String String String
data Envelope = Envelope String String String Target Value
data Authorization = Authorization String String
-- | Session-scoped download processing.
--
-- Frozen at process start:
--   * 'sessionBaseline' — every .json path and its (size, mtime) stamp then
--   * 'sessionStarted' — wall clock when this connector began (diagnostics only)
--
-- Membership in the baseline, not wall clock, decides what belongs to an
-- earlier session. A path absent from the frozen baseline necessarily appeared
-- after the session began, whatever mtime the browser wrote to it. An envelope
-- is processable when:
--   * its path is not in the baseline (it appeared after we froze it), or
--   * its path is in the baseline but the stamp changed (re-downloaded over the
--     same filename).
-- A path still carrying its exact baseline stamp is an untouched leftover and
-- is never processed.
--
-- discover, await, the watch loop, and the post-authorization re-scan all use
-- this gate.
data DownloadManager = DownloadManager
  { downloadLock :: MVar (),
    sessionStarted :: UTCTime,
    sessionBaseline :: Map.Map FilePath DownloadStamp
  }

newDownloadManager :: IO DownloadManager
newDownloadManager = do
  lock <- newMVar ()
  started <- getCurrentTime
  baseline <-
    do
      outcome <- try captureBaseline :: IO (Either SomeException (Map.Map FilePath DownloadStamp))
      pure (either (const Map.empty) id outcome)
  pure (DownloadManager lock started baseline)
  where
    captureBaseline = do
      downloads <- downloadsDirectory
      createDirectoryIfMissing True downloads
      downloadSnapshot downloads

instance FromJSON Authorization where
  parseJSON = withObject "Authorization" $ \o ->
    Authorization <$> o .: "interaction_id" <*> o .: "authorization"

instance ToJSON Authorization where
  toJSON (Authorization interaction token) = object ["interaction_id" .= interaction, "authorization" .= token]

instance FromJSON Envelope where
  -- LLAMBDA-DESIGN:CONN-ENVELOPE-SCHEMA
  parseJSON = withObject "LLAMBDA_DOWNLOAD_PATCH_V1" $ \o -> do
    rejectUnknown ["schema", "interaction_id", "patch_id", "authorization", "target", "patch"] o
    schema <- o .: "schema"
    when (schema /= ("LLAMBDA_DOWNLOAD_PATCH_V1" :: String)) (fail "unsupported envelope schema")
    interaction <- o .: "interaction_id"
    patchId <- o .: "patch_id"
    authorization <- o .: "authorization"
    target <- o .: "target" >>= parseTarget
    patch <- o .: "patch"
    validatePatch target patch
    unless (validSymbol interaction && validSymbol patchId && length authorization >= 32 && length authorization <= 256) (fail "invalid interaction, patch id, or authorization")
    pure (Envelope interaction patchId authorization target patch)

parseTarget :: Value -> Parser Target
parseTarget = withObject "target" $ \o -> do
  rejectUnknown ["collection", "gizmo", "gadget", "agent"] o
  target@(Target collection gizmo gadget agent) <- Target <$> o .: "collection" <*> o .: "gizmo" <*> o .: "gadget" <*> o .: "agent"
  unless (all validSymbol [collection, gizmo, gadget, agent]) (fail "invalid symbolic target")
  pure target

validatePatch :: Target -> Value -> Parser ()
validatePatch (Target _ _ _ agent) = withObject "patch" $ \o -> do
  rejectUnknown ["format", "agent", "title", "semantic", "files"] o
  schema <- o .: "format"
  patchAgent <- o .: "agent"
  _ <- o .: "title" :: Parser String
  -- Optional, because the lander this delegates to never reads it.
  -- gadget-land-json-file applies a payload from "files" and checks "agent";
  -- semantic names the kind of edit for a human and for Elliot's own templates.
  -- Requiring it here made the connector stricter than the thing it hands the
  -- patch to, so a patch Elliot would land was refused at the door -- and the
  -- refusal named every field as unknown, which points the author at the patch
  -- format rather than at the missing envelope around it.
  _ <- o .:? "semantic" :: Parser (Maybe String)
  unless (schema == ("LS_FORK_JSON_PATCH_V1" :: String) && patchAgent == agent) (fail "patch schema or agent does not match envelope")
  files <- o .: "files" :: Parser [Value]
  when (length files > 200) (fail "too many patch files")
  mapM_ validateFile files

validateFile :: Value -> Parser ()
validateFile = withObject "patch file" $ \o -> do
  rejectUnknown ["op", "path", "content"] o
  operation <- o .: "op" :: Parser String
  path <- o .: "path" :: Parser String
  unless (operation `elem` ["upsert", "delete"] && validPatchPath path) (fail "invalid patch file operation or path")
  content <- o .:? "content" :: Parser (Maybe String)
  case (operation, content) of
    ("upsert", Nothing) -> fail "upsert patch file requires content"
    ("delete", Just value) | not (null value) -> fail "delete patch file content must be absent or empty"
    _ -> pure ()
  when (maybe False ((> 512 * 1024) . length) content) (fail "patch file content exceeds 512 KiB")

validPatchPath :: String -> Bool
-- LLAMBDA-DESIGN:CONN-PATCH-PATH
validPatchPath path =
  not (null path)
    && length path <= 512
    && head path /= '/'
    && ':' `notElem` path
    && '\\' `notElem` path
    && all validSegment (splitOnSlash path)
  where
    validSegment segment = not (null segment) && segment /= "." && segment /= ".."

splitOnSlash :: String -> [String]
splitOnSlash value =
  case break (== '/') value of
    (segment, []) -> [segment]
    (segment, _ : rest) -> segment : splitOnSlash rest

rejectUnknown :: [String] -> Object -> Parser ()
rejectUnknown allowedFields fields =
  case [Key.toString key | key <- KeyMap.keys fields, Key.toString key `notElem` allowedFields] of
    [] -> pure ()
    unknown -> fail ("unknown fields: " ++ intercalate ", " unknown)

validSymbol :: String -> Bool
validSymbol value = not (null value) && length value <= 128 && all (\c -> isAlphaNum c || c `elem` ("-_" :: String)) value

authorizationsPath :: IO FilePath
authorizationsPath = do
  dir <- getXdgDirectory XdgConfig "llambda"
  pure (dir </> "interaction-authorizations.jsonl")

-- | How many share tokens to retain per interaction.
--
-- Each "Enable ChatGPT access" mints a new token. Patches sealed under an older
-- still-valid share must keep working until the author reseals, so registration
-- is append (deduped) with a hard cap rather than replace.
maxAuthorizationsPerInteraction :: Int
maxAuthorizationsPerInteraction = 8

registerAuthorizationBody :: BS.ByteString -> IO (Either String ())
-- LLAMBDA-DESIGN:CONN-TOKEN-REGISTER
registerAuthorizationBody body =
  case eitherDecodeStrict' body of
    Left problem -> pure (Left problem)
    Right authorization@(Authorization interaction token)
      | not (validSymbol interaction) || length token < 32 || length token > 256 -> pure (Left "invalid authorization")
      | otherwise -> do
          path <- authorizationsPath
          createDirectoryIfMissing True (takeDirectory path)
          existing <- readAuthorizations
          let others = [entry | entry@(Authorization other _) <- existing, other /= interaction]
              prior = [entry | entry@(Authorization same _) <- existing, same == interaction]
              -- Newest first so the cap drops the oldest tokens, not the latest.
              merged = take maxAuthorizationsPerInteraction (authorization : filter (not . sameToken authorization) prior)
          RW.writeFileTextAs path (unlines [showJson entry | entry <- others ++ merged])
          pure (Right ())
  where
    sameToken (Authorization _ left) (Authorization _ right) = left == right

-- | The interaction an authorization body names, if it is a valid one.
--
-- Kept separate from registration so the caller can act on the interaction
-- without this module having to know what adoption means. Returns Nothing on
-- anything registration would itself have refused, so a caller cannot act on a
-- body that was rejected.
authorizedInteractionBody :: BS.ByteString -> IO (Maybe String)
authorizedInteractionBody body =
  pure $ case eitherDecodeStrict' body of
    Left _ -> Nothing
    Right (Authorization interaction token)
      | not (validSymbol interaction) || length token < 32 || length token > 256 -> Nothing
      | otherwise -> Just interaction

readAuthorizations :: IO [Authorization]
readAuthorizations = do
  path <- authorizationsPath
  present <- doesFileExist path
  if not present then pure [] else do
    text <- RW.readFileStrict path
    length text `seq` pure [entry | line <- lines text, Just entry <- [decodeStrict' (ascii line)]]

-- | True when the envelope names an interaction and share token that this
-- connector has previously registered (any of up to eight retained tokens).
authorized :: String -> String -> IO Bool
-- LLAMBDA-DESIGN:CONN-TOKEN-AUTH
authorized interaction token = do
  entries <- readAuthorizations
  pure (any (authorizationMatches interaction token) entries)

authorizationMatches :: String -> String -> Authorization -> Bool
authorizationMatches interaction token (Authorization expected supplied) =
  expected == interaction && BA.constEq (ascii supplied) (ascii token)

watchDownloads :: DownloadManager -> IO ()
-- LLAMBDA-DESIGN:CONN-WATCH-BASELINE
watchDownloads manager = do
  -- Say which folder is being watched, and say so loudly if it cannot be.
  --
  -- This runs on a forked thread. An exception here -- the folder unreadable
  -- under a packaged install, a permission the container was never granted --
  -- killed that thread in silence: the listener still answered, the console
  -- still prompted, and nothing ever detected a patch. A connector that is not
  -- watching must not look identical to one that is.
  outcome <- try setup :: IO (Either SomeException FilePath)
  case outcome of
    Left problem -> do
      RW.putStrLn ("download watcher DID NOT START: " ++ show problem)
      RW.putStrLn "  patches downloaded to this machine will not be detected."
      RW.putStrLn "  set LLAMBDA_DOWNLOADS_DIR to a folder this connector can read."
    Right downloads -> do
      RW.putStrLn ("watching for patches in " ++ downloads)
      RW.putStrLn
        ( "  session gate: "
            ++ show (Map.size (sessionBaseline manager))
            ++ " pre-existing envelope(s) ignored until re-downloaded (stamp change from the frozen baseline)"
        )
  where
    setup = do
      downloads <- downloadsDirectory
      createDirectoryIfMissing True downloads
      -- Watch known-set starts as the frozen session baseline so pre-existing
      -- paths are never "new" unless they disappear and reappear under a new name.
      let known = sessionBaseline manager
      _ <- forkIO (watchLoop manager downloads known)
      pure downloads

type DownloadStamp = (Integer, UTCTime)

watchLoop :: DownloadManager -> FilePath -> Map.Map FilePath DownloadStamp -> IO ()
watchLoop manager downloads known = do
  threadDelay 2000000
  -- A throw anywhere in a pass (a snapshot on an unreadable Downloads, say) used
  -- to kill this forked thread in silence: the connector then looked healthy but
  -- watched nothing. Report the pass and carry the old known-set forward instead.
  outcome <- try (watchPass manager downloads known) :: IO (Either SomeException (Map.Map FilePath DownloadStamp))
  next <- case outcome of
    Left problem -> do
      RW.putStrLn ("download watch pass failed (still watching): " ++ show problem)
      pure known
    Right updated -> pure updated
  watchLoop manager downloads next

watchPass :: DownloadManager -> FilePath -> Map.Map FilePath DownloadStamp -> IO (Map.Map FilePath DownloadStamp)
watchPass manager downloads known = do
  current <- downloadSnapshot downloads
  let candidates = sessionCandidates manager (changedDownloads known current) current
  completed <- filterM (processSafely manager) candidates
  latest <- downloadSnapshot downloads
  -- Always retain baseline paths in `known` so they never re-enter as candidates
  -- merely because their stamp was omitted from a partial update.
  let retained = Map.union (Map.intersection known latest) (Map.intersection (sessionBaseline manager) latest)
      next = foldl' (\seen path -> maybe seen (\stamp -> Map.insert path stamp seen) (Map.lookup path latest)) retained completed
  pure next

-- | Process only envelopes that arrived after this connector session started.
--
-- Pre-session leftovers are never candidates — including when this is invoked
-- after a share-token registration or when the user types `discover`.
discoverDownloads :: DownloadManager -> IO [FilePath]
discoverDownloads manager = do
  downloads <- downloadsDirectory
  createDirectoryIfMissing True downloads
  current <- downloadSnapshot downloads
  let candidates = sessionCandidates manager (Map.keys current) current
  filterM (processSafely manager) candidates

-- | Wait for the next session-new JSON patch envelope and process it.
awaitDownloads :: DownloadManager -> IO [FilePath]
awaitDownloads manager = do
  downloads <- downloadsDirectory
  createDirectoryIfMissing True downloads
  -- Known set is baseline ∪ current so only truly new paths after await begins
  -- (and after session start) can fire.
  current <- downloadSnapshot downloads
  let known = Map.union (sessionBaseline manager) current
  awaitLoop manager downloads known

awaitLoop :: DownloadManager -> FilePath -> Map.Map FilePath DownloadStamp -> IO [FilePath]
awaitLoop manager downloads known = do
  threadDelay 500000
  current <- downloadSnapshot downloads
  let candidates = sessionCandidates manager (changedDownloads known current) current
  completed <- filterM (processSafely manager) candidates
  if null completed then awaitLoop manager downloads known else pure completed

-- | Remove only direct .json files from Downloads. Other files and all
-- subdirectories are deliberately outside this command's scope.
cleanDownloads :: DownloadManager -> IO [FilePath]
cleanDownloads (DownloadManager lock _ _) = withMVar lock $ \_ -> do
  downloads <- downloadsDirectory
  createDirectoryIfMissing True downloads
  names <- listDirectory downloads
  let candidates = [downloads </> name | name <- names, map toLower (takeExtension name) == ".json"]
  files <- filterM doesFileExist candidates
  mapM_ removeFile files
  pure files

changedDownloads :: Map.Map FilePath DownloadStamp -> Map.Map FilePath DownloadStamp -> [FilePath]
changedDownloads known current =
  [path | (path, stamp) <- Map.toList current, Map.lookup path known /= Just stamp]

-- | Session gate for discover / watch / await / auth re-scan.
sessionCandidates :: DownloadManager -> [FilePath] -> Map.Map FilePath DownloadStamp -> [FilePath]
sessionCandidates manager paths current =
  [ path
    | path <- paths,
      Just stamp <- [Map.lookup path current],
      envelopeEligible manager path stamp
  ]

-- | True only for envelopes that arrived (or were replaced) after this session
-- began. Session membership is decided by the frozen baseline, not by wall
-- clock: comparing against 'sessionStarted' was unreliable because a browser
-- (or the download tool) can stamp a freshly saved file with the server's
-- Last-Modified time, which can predate session start and wrongly disqualified
-- a genuinely new patch. Unchanged pre-session files never pass, even under
-- discover.
envelopeEligible :: DownloadManager -> FilePath -> DownloadStamp -> Bool
envelopeEligible (DownloadManager _ _ baseline) path stamp =
  case Map.lookup path baseline of
    Nothing -> True
    Just baselineStamp -> stamp /= baselineStamp

downloadSnapshot :: FilePath -> IO (Map.Map FilePath DownloadStamp)
downloadSnapshot downloads = do
  names <- listDirectory downloads
  stamped <- mapM stamp [downloads </> name | name <- names, map toLower (takeExtension name) == ".json"]
  pure (Map.fromList [entry | Just entry <- stamped])
  where
    stamp path = do
      outcome <- try ((,) path <$> ((,) <$> getFileSize path <*> getModificationTime path)) :: IO (Either SomeException (FilePath, DownloadStamp))
      pure (either (const Nothing) Just outcome)

downloadsDirectory :: IO FilePath
downloadsDirectory = do
  override <- lookupEnv "LLAMBDA_DOWNLOADS_DIR"
  case override of
    Just path | not (null path) -> canonicalizePath path
    _ -> (</> "Downloads") <$> getHomeDirectory

processSafely :: DownloadManager -> FilePath -> IO Bool
processSafely manager@(DownloadManager lock _ _) path = do
  progress Nothing "detected" ("file=" ++ takeFileName path)
  progress Nothing "queued" "waiting for the download processing lock"
  withMVar lock $ \_ -> do
    progress Nothing "processing" ("file=" ++ takeFileName path)
    -- Defence in depth: never land a pre-session envelope even if a caller
    -- forgot sessionCandidates. Return False so filterM does not report it as
    -- "discovered and handled".
    stampNow <- try ((,) <$> getFileSize path <*> getModificationTime path) :: IO (Either SomeException DownloadStamp)
    case stampNow of
      Left problem -> progress Nothing "disappeared" (show problem) >> pure False
      Right stamp
        | not (envelopeEligible manager path stamp) -> progress Nothing "ignored" "not new in this connector session" >> pure False
        | otherwise -> do
            outcome <- try (processFile path) :: IO (Either SomeException ())
            case outcome of
              Left problem
                -- Unstable download: leave out of the known set so the next poll retries.
                | "patch download is not stable yet" `isInfixOf` show problem -> progress Nothing "waiting" "download is not stable yet" >> pure False
                -- Auth can be fixed without the envelope changing (share re-registered).
                | "interaction authorization refused" `isInfixOf` show problem -> do
                    progress Nothing "authorization-wait" (takeFileName path)
                    RW.putStrLn ("download patch waiting for authorization: " ++ takeFileName path)
                    RW.putStrLn "  the envelope share token is not in interaction-authorizations.jsonl"
                    RW.putStrLn "  fix: on llambda.net click Enable ChatGPT access while this connector is open,"
                    RW.putStrLn "  then seal the patch with that share URL's ?share= token (not a new invented one)."
                    pure False
                | otherwise -> do
                    progress Nothing "refused" (takeFileName path ++ ": " ++ show problem)
                    RW.putStrLn ("download patch refused: " ++ takeFileName path ++ ": " ++ show problem)
                    void (try (mirrorRefusal path (show problem)) :: IO (Either SomeException ()))
                    pure True
              Right () -> pure True

-- | Send a refusal back through the mirror, not only to this console.
--
-- Everything that reaches Landing is already mirrored, success or failure, so an
-- agent watching the interaction sees results. A refusal happens earlier -- the
-- envelope did not parse, was too large, or named nothing we recognise -- and
-- until now it went to stdout alone. That is precisely the failure an agent
-- authoring patches hits most, because it is the format that is wrong, and the
-- author is on the other side of the mirror with no way to read this window.
--
-- Addressed to the active identity rather than to any interaction the file
-- names. A document that failed to parse has no trustworthy id in it, and
-- honouring one would let any file dropped in Downloads post into an
-- interaction of its choosing. The active identity is this machine's own.
mirrorRefusal :: FilePath -> String -> IO ()
mirrorRefusal path problem = do
  text <- try (RW.readFileStrict path) :: IO (Either SomeException String)
  case text of
    Left _ -> pure ()
    Right content
      -- Only speak for files that were meant for us. Downloads collects json
      -- from everywhere, and a refusal message for each would be noise that
      -- teaches an agent nothing about its own patch.
      | not (any (`isInfixOf` content) ["LLAMBDA_DOWNLOAD_PATCH_V1", "LS_FORK_JSON_PATCH_V1"]) -> pure ()
      | otherwise -> do
          let body =
                unlines
                  [ "LLAMBDA_PATCH_REFUSED_V1",
                    "file: " ++ takeFileName path,
                    "refused: " ++ problem
                  ]
          void (SignedMessages.leaveActiveMessage "landing-refused" body)

processFile :: FilePath -> IO ()
-- LLAMBDA-DESIGN:CONN-WATCH-STABLE
processFile path = do
  progress Nothing "stability-check" ("file=" ++ takeFileName path)
  size <- getFileSize path
  when (size > 1024 * 1024) (fail "patch envelope exceeds 1 MiB")
  threadDelay 500000
  stableSize <- getFileSize path
  when (not (downloadStable size stableSize)) (fail "patch download is not stable yet")
  progress Nothing "stable" ("bytes=" ++ show stableSize)
  decoded <- eitherDecodeFileStrict' path
  Envelope interaction patchId token (Target collection gizmo gadget agent) patch <- either fail pure decoded
  progress (Just patchId) "validated" ("target=" ++ collection ++ ":" ++ gizmo ++ "/" ++ gadget ++ " agent=" ++ agent)
  progress (Just patchId) "authorization-check" ("interaction=" ++ interaction)
  allowed <- authorized interaction token
  unless allowed (fail "interaction authorization refused")
  progress (Just patchId) "authorized" "share token accepted"
  -- LLAMBDA-DESIGN:CONN-PATCH-IDEMPOTENT
  duplicate <- Landing.downloadedResultExists interaction patchId
  if duplicate
    then progress (Just patchId) "duplicate" "already completed successfully; no second landing"
    else do
      progress (Just patchId) "collection-resolve" ("collection=" ++ collection)
      resolved <- Collections.resolveCollection collection
      case resolved of
        Left problem -> do
          progress (Just patchId) "collection-refused" problem
          result <- Landing.recordDownloadedFailure interaction patchId collection (gizmo ++ "/" ++ gadget) agent [] problem
          progress (Just patchId) "terminal-failure" ("result=" ++ show (Landing.resultId result) ++ " " ++ Landing.resultSummary result)
        Right root -> do
          progress (Just patchId) "collection-resolved" ("root=" ++ root)
          localPatch <- extractedPatchPath patchId
          RW.writeFileLazyBytes localPatch (encode patch)
          progress (Just patchId) "extracted" ("path=" ++ localPatch)
          progress (Just patchId) "landing-start" ("target=" ++ gizmo ++ "/" ++ gadget)
          result <- Landing.landDownloadedPatch interaction patchId collection root gizmo gadget agent localPatch
          let terminalStage = if Landing.resultOk result then "terminal-success" else "terminal-failure"
          progress (Just patchId) terminalStage ("result=" ++ show (Landing.resultId result) ++ " " ++ Landing.resultSummary result)

progress :: Maybe String -> String -> String -> IO ()
progress patchId stage detail = do
  now <- getCurrentTime
  let patch = maybe "pending" id patchId
      timestamp = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" now
  RW.putStrLn ("[" ++ timestamp ++ "] patch=" ++ patch ++ " stage=" ++ stage ++ " " ++ detail)

downloadStable :: Integer -> Integer -> Bool
downloadStable = (==)

extractedPatchPath :: String -> IO FilePath
extractedPatchPath patchId = do
  dir <- getXdgDirectory XdgConfig "llambda"
  let patchDir = dir </> "downloaded-patches"
  createDirectoryIfMissing True patchDir
  pure (patchDir </> patchId <.> "json")

showJson :: ToJSON a => a -> String
showJson = map (chr . fromIntegral) . BS.unpack . BL.toStrict . encode

ascii :: String -> BS.ByteString
ascii = BS.pack . map (fromIntegral . ord)
