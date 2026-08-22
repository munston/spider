{-# LANGUAGE OverloadedStrings #-}

module LlambdaConnector.Cog where

import Crypto.Error
import qualified Crypto.PubKey.Ed25519 as Ed25519
import Control.Concurrent
import Control.Exception
import Data.Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Map.Strict as Map
import Data.Time.Calendar
import Data.Time.Clock
import qualified Collections
import qualified ConnectorIdentity as Identity
import qualified ConnectorOrigin as Origin
import qualified DownloadWatcher as Watcher
import qualified Landing
import LlambdaConnector.Gearbox
import qualified SignedMessages
import System.Directory
import System.Environment
import System.FilePath
import System.IO
import System.Process
import System.Timeout
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.Version as Version

connectorCogReport :: IO String
connectorCogReport = do
  gears <- connectorGears
  let healthy = gearboxHealthy gears
      mockCaught = mutationDetected gears
  pure . unlines $
    [ "connector-cog: " ++ tag (healthy && mockCaught),
      "connector-gear-count: " ++ show (length gears),
      "connector-gear-floor: " ++ show (length expectedGears),
      "connector-gearbox-coherent: " ++ tag healthy,
      "connector-mock-detected: " ++ tag mockCaught
    ]
      ++ [gearName gear ++ ": " ++ tag (gearOk gear) | gear <- gears]

connectorGears :: IO [Gear]
connectorGears = do
  identityGears <- identityChecks
  (watcherReady, watcherCompletion) <- watcherLifecycle
  replHandle <- replHandleCheck
  pure
    ( [ Gear "CONN-COLLECTION-SYMBOL" collectionSymbol,
        Gear "CONN-ORIGIN-GATE" originGate,
        Gear "CONN-ENVELOPE-SCHEMA" envelopeSchema,
        Gear "CONN-PATCH-PATH" envelopePaths,
        Gear "CONN-TOKEN-AUTH" envelopeAuthorization,
        Gear "CONN-WATCH-BASELINE" watcherBaseline,
        Gear "CONN-WATCH-READY" watcherReady,
        Gear "CONN-WATCH-COMPLETION" watcherCompletion,
        Gear "CONN-WATCH-STABLE" watcherStable,
        Gear "CONN-REPL-HANDLE" replHandle,
        Gear "CONN-VERSION-STAMP" versionStamp,
        Gear "CONN-PATCH-IDEMPOTENT" resultIdempotency,
        Gear "CONN-MICRON-TRUSTED-ROOT" micronTrustedRoot,
        Gear "CONN-SPAWN-RESULT" spawnResult,
        Gear "CONN-MICRON-CLASSIFY" micronClassify,
        Gear "CONN-DIAGNOSTICS-LIMIT" landingDiagnostics,
        Gear "CONN-SIGNED-PUBLISH" signedPublish,
        Gear "CONN-SIGNED-ACK" resultSignedAck,
        Gear "CONN-RESULT-SEQUENCE" resultSequence,
        Gear "CONN-MESSAGE-SEQUENCE" messageSequence
      ]
        ++ identityGears
    )

collectionSymbol :: Bool
collectionSymbol = Collections.validId "work_1" && all (not . Collections.validId) ["", "../work", "C:work", "work/path"]

envelopeSchema :: Bool
envelopeSchema = accepts validEnvelope && not (accepts (replace "\"title\":\"cog\"," "" validEnvelope)) && not (accepts (replace "\"patch_id\"" "\"unknown\"" validEnvelope))

envelopePaths :: Bool
envelopePaths =
  all Watcher.validPatchPath ["llambda-site.gizmo/a.hs", "notes/read_me-1.txt"]
    && all (not . Watcher.validPatchPath) ["../a.hs", "/a.hs", "C:/a.hs", "a\\b.hs", "a//b", "a/./b", "a/../b"]

envelopeAuthorization :: Bool
envelopeAuthorization =
  Watcher.authorizationMatches "interaction" token (Watcher.Authorization "interaction" token)
    && not (Watcher.authorizationMatches "other" token (Watcher.Authorization "interaction" token))
    && not (Watcher.authorizationMatches "interaction" (token ++ "x") (Watcher.Authorization "interaction" token))

watcherBaseline :: Bool
watcherBaseline = Watcher.changedDownloads oldSnapshot newSnapshot == ["new.json"] && null (Watcher.changedDownloads oldSnapshot oldSnapshot)

watcherStable :: Bool
watcherStable = Watcher.downloadStable 100 100 && not (Watcher.downloadStable 100 101)

versionStamp :: Bool
versionStamp =
  let version = Version.Version 0 2 11 0
      cabalText = "cabal-version: 3.0\nname: local-connector\nversion: 0.2.0.0\n"
   in Version.parseVersion (Version.renderVersionFull version) == Right version
        && Version.rewriteCabalVersion version cabalText
          == Right "cabal-version: 3.0\nname: local-connector\nversion: 0.2.11.0\n"

-- A pipe is non-seekable and reproduces the console failure. Preparing it a
-- second time after one character has been buffered must be a no-op.
replHandleCheck :: IO Bool
replHandleCheck = do
  (_, output, _, processHandle) <-
    createProcess (proc "cmd.exe" ["/c", "echo await"]) {std_out = CreatePipe}
  case output of
    Nothing -> waitForProcess processHandle >> pure False
    Just handle -> do
      outcome <- try $ do
        RW.prepareHandle handle
        _ <- hGetChar handle
        RW.prepareHandle handle
      hClose handle
      _ <- waitForProcess processHandle
      pure (either (const False) (const True) (outcome :: Either SomeException ()))

-- Exercise the actual watcher and the actual await subscription. The delay is
-- intentional: it proves that a completion produced before `await` is entered
-- remains buffered instead of being lost to a competing scanner.
watcherLifecycle :: IO (Bool, Bool)
watcherLifecycle = withTemporaryDownloads $ \downloads -> do
  manager <- Watcher.newDownloadManager
  bracket (forkIO (Watcher.watchDownloads manager)) killThread $ \_ -> do
    ready <- timeout 2000000 (Watcher.awaitWatcherReady manager)
    case ready of
      Just (Right watched) -> do
        let incoming = downloads </> "incoming.json"
        RW.writeFileTextAs incoming "{}"
        threadDelay 3500000
        completed <- timeout 1000000 (Watcher.awaitDownloads manager)
        pure (equalPath watched downloads, fmap (map takeFileName) completed == Just ["incoming.json"])
      _ -> pure (False, False)

withTemporaryDownloads :: (FilePath -> IO a) -> IO a
withTemporaryDownloads action = do
  temporary <- getTemporaryDirectory
  bracket (freshDirectory temporary) removeDirectoryRecursive $ \downloads -> do
    previous <- lookupEnv "LLAMBDA_DOWNLOADS_DIR"
    bracket_ (setEnv "LLAMBDA_DOWNLOADS_DIR" downloads) (restore previous) (action downloads)
  where
    freshDirectory temporary = do
      (path, handle) <- openTempFile temporary "llambda-connector-cog"
      hClose handle
      removeFile path
      createDirectory path
      canonicalizePath path
    restore Nothing = unsetEnv "LLAMBDA_DOWNLOADS_DIR"
    restore (Just value) = setEnv "LLAMBDA_DOWNLOADS_DIR" value

equalPath :: FilePath -> FilePath -> Bool
equalPath left right = normalise left == normalise right

originGate :: Bool
originGate =
  all Origin.originAllowed allowedOrigins
    && all (not . Origin.originAllowed) refusedOrigins
    && not (Origin.originAuthorized "GET" "/results" [("origin", "https://attacker.example")])
    && not (Origin.originAuthorized "POST" "/results/1/ack" [])
    && Origin.originAuthorized "GET" "/health" []
  where
    allowedOrigins =
      [ "https://llambda.net",
        "https://www.llambda.net",
        "https://agent.llambda.net",
        "https://preview.llambda.pages.dev",
        "http://localhost:8788",
        "http://127.0.0.1:8788"
      ]
    refusedOrigins =
      [ "https://attacker.example/llambda.net",
        "https://attacker.example?next=.llambda.net",
        "https://user@preview.llambda.pages.dev",
        "https://llambda.net.attacker.example",
        "https://.llambda.net",
        "https://bad-.llambda.net",
        "https://UPPER.llambda.net",
        "http://llambda.net",
        "https://llambda.net:443",
        "https://preview.llambda.pages.dev/path"
      ]

micronTrustedRoot :: Bool
micronTrustedRoot = Landing.micronArguments "C:/trusted" "site" "host" "ed" "patch.json" == ["--collection-root", "C:/trusted", "receive", "site", "host", "ed", "patch.json"]

spawnResult :: Bool
spawnResult = Landing.spawnFailureDetails "missing" == (["missing"], "micron could not start: missing")

micronClassify :: Bool
micronClassify =
  Landing.micronBuilt "landed and built"
    && Landing.micronLanded "landed and built"
    && Landing.micronBuilt "crashed and synchronized from lane: gadget-agents/site/host/guy"
    && Landing.micronLanded "crashed and synchronized from lane: gadget-agents/site/host/guy"
    && Landing.micronLanded "landed, promoted, and synchronized:"
    && not (Landing.micronBuilt "landed, promoted, and synchronized:")

landingDiagnostics :: Bool
landingDiagnostics = Landing.diagnosticsOf diagnosticText == take Landing.maxDiagnostics (lines diagnosticText)

resultIdempotency :: Bool
resultIdempotency = Landing.downloadedResultPresent "interaction" "patch" [sampleResult] && not (Landing.downloadedResultPresent "interaction" "other" [sampleResult])

resultSignedAck :: Bool
resultSignedAck = not (Landing.ackAllowed sampleResult False) && Landing.ackAllowed sampleResult True && Landing.ackAllowed (sampleResult {Landing.resultInteraction = Nothing}) False

signedPublish :: Bool
signedPublish = not (Landing.publicationAllowed (Just "interaction") False) && Landing.publicationAllowed (Just "interaction") True && Landing.publicationAllowed Nothing False

resultSequence :: Bool
resultSequence = Landing.nextResultId 20 [sampleResult] == 21 && Landing.nextResultId 0 [sampleResult] == 8

messageSequence :: Bool
messageSequence = SignedMessages.nextMessageId 20 [sampleMessage] == 21 && SignedMessages.nextMessageId 0 [sampleMessage] == 8

identityChecks :: IO [Gear]
identityChecks =
  case Identity.makeIdentity "interaction" (BS.pack [0 .. 31]) of
    Left _ -> pure (failedIdentityGears)
    Right identity -> do
      let payload = "connector-cog-payload"
          signatureText = Identity.signIdentity identity payload
          verified = case (Identity.decodeBase64Url signatureText >>= makeSignature) of
            Left _ -> False
            Right signature -> Ed25519.verify (Identity.identityPublic identity) payload signature
          message = SignedMessages.SignedMessage 7 "interaction" "2026-08-09T00:00:00Z" "landing-result" resultText (Identity.publicKeyText identity) signatureText
      pure
        [ Gear "CONN-IDENTITY-ED25519" (length (Identity.publicKeyText identity) == 43 && verified),
          Gear "CONN-MESSAGE-CANONICAL" (not (BS.null (SignedMessages.canonicalMessage message)) && SignedMessages.landingResultId resultText == Just 7 && SignedMessages.isLandingResult "interaction" 7 message)
        ]

makeSignature :: BS.ByteString -> Either String Ed25519.Signature
makeSignature bytes = case Ed25519.signature bytes of
  CryptoFailed problem -> Left (show problem)
  CryptoPassed signature -> Right signature

failedIdentityGears :: [Gear]
failedIdentityGears = [Gear name False | name <- ["CONN-IDENTITY-ED25519", "CONN-MESSAGE-CANONICAL"]]

accepts :: String -> Bool
accepts source = maybe False (const True) (decode (BL.pack source) :: Maybe Watcher.Envelope)

replace :: String -> String -> String -> String
replace needle replacement source = case breakOn needle source of
  Nothing -> source
  Just (before, after) -> before ++ replacement ++ after

breakOn :: String -> String -> Maybe (String, String)
breakOn needle = go ""
  where
    go _ [] = Nothing
    go before rest | needle `prefix` rest = Just (reverse before, drop (length needle) rest)
    go before (char : rest) = go (char : before) rest

prefix :: String -> String -> Bool
prefix [] _ = True
prefix _ [] = False
prefix (a : as) (b : bs) = a == b && prefix as bs

tag :: Bool -> String
tag True = "ok"
tag False = "fail"

token :: String
token = replicate 32 'a'

validEnvelope :: String
validEnvelope =
  "{\"schema\":\"LLAMBDA_DOWNLOAD_PATCH_V1\",\"interaction_id\":\"interaction\",\"patch_id\":\"patch\",\"authorization\":\""
    ++ token
    ++ "\",\"target\":{\"collection\":\"work\",\"gizmo\":\"llambda-site\",\"gadget\":\"aws-host\",\"agent\":\"ed\"},\"patch\":{\"format\":\"LS_FORK_JSON_PATCH_V1\",\"agent\":\"ed\",\"title\":\"cog\",\"semantic\":\"verification\",\"files\":[{\"op\":\"upsert\",\"path\":\"llambda-site.gizmo/notes/cog.txt\",\"content\":\"ok\"}]}}"

stamp :: UTCTime
stamp = UTCTime (fromGregorian 2026 8 9) 0

oldSnapshot, newSnapshot :: Map.Map FilePath Watcher.DownloadStamp
oldSnapshot = Map.fromList [("old.json", (10, stamp))]
newSnapshot = Map.fromList [("old.json", (10, stamp)), ("new.json", (20, stamp))]

diagnosticText :: String
diagnosticText = unlines ["wires:cabal:error " ++ show value | value <- [1 .. Landing.maxDiagnostics]]

resultText :: String
resultText = "{\"id\":7}"

sampleResult :: Landing.LandingResult
sampleResult = Landing.LandingResult 7 "2026-08-09T00:00:00Z" "work" "llambda-site/aws-host" "ed" (Just "interaction") (Just "patch") True (Just True) True [] "landed and compiled"

sampleMessage :: SignedMessages.SignedMessage
sampleMessage = SignedMessages.SignedMessage 7 "interaction" "2026-08-09T00:00:00Z" "landing-result" resultText "public" "signature"
