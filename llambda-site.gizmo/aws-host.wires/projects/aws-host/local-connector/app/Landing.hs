{-# LANGUAGE OverloadedStrings #-}

-- | Landing a patch locally and recording what happened, in a shape the browser
-- can upload.
--
-- The boundary this sits on: the connector drives micron on this machine, and
-- the browser collects the result over the local listener and uploads it to the
-- user's llambda interaction. The connector never talks to llambda, and ChatGPT
-- never talks to the connector. Everything crossing the machine boundary does so
-- through the browser the user is already authenticated in.
--
-- That is why the result is structured rather than a blob of console output.
-- Something on the far side has to display it and reason about it, so the
-- diagnostics are extracted here, where the pretifier's vocabulary is known,
-- rather than left for a web page to guess at.
module Landing where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Aeson
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Char
import Data.IORef
import Data.List
import Data.Time.Clock
import Data.Time.Format
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import qualified System.IO as IO
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
import qualified Mog
import qualified SignedMessages
import qualified ReadWriteAndType as RW

-- | What one landing produced.
data LandingResult = LandingResult
  { resultId :: Int,
    resultAt :: String,
    resultCollection :: String,
    resultTarget :: String,
    resultAgent :: String,
    resultInteraction :: Maybe String,
    resultPatch :: Maybe String,
    resultLandOk :: Bool,
    resultBuildOk :: Maybe Bool,
    resultOk :: Bool,
    resultDiagnostics :: [String],
    resultSummary :: String
  }

instance ToJSON LandingResult where
  toJSON r =
    object
      [ "id" .= resultId r,
        "at" .= resultAt r,
        "collection" .= resultCollection r,
        "target" .= resultTarget r,
        "agent" .= resultAgent r,
        "interaction_id" .= resultInteraction r,
        "patch_id" .= resultPatch r,
        "land_ok" .= resultLandOk r,
        "build_ok" .= resultBuildOk r,
        "ok" .= resultOk r,
        "diagnostics" .= resultDiagnostics r,
        "summary" .= resultSummary r
      ]

instance FromJSON LandingResult where
  parseJSON = withObject "LandingResult" $ \o -> do
    ok <- o .: "ok"
    LandingResult
      <$> o .: "id"
      <*> o .: "at"
      <*> o .: "collection"
      <*> o .: "target"
      <*> o .: "agent"
      <*> o .:? "interaction_id"
      <*> o .:? "patch_id"
      <*> o .:? "land_ok" .!= ok
      <*> o .:? "build_ok"
      <*> pure ok
      <*> o .: "diagnostics"
      <*> o .: "summary"

resultsPath :: IO FilePath
resultsPath = do
  dir <- getXdgDirectory XdgConfig "llambda"
  pure (dir </> "results.jsonl")

acknowledgedPath :: IO FilePath
acknowledgedPath = do
  dir <- getXdgDirectory XdgConfig "llambda"
  pure (dir </> "results-acknowledged.txt")

-- | Run a landing through micron and record the outcome.
--
-- The collection root is passed explicitly, having been resolved from the
-- allowlist by the caller. Micron is never told to find its own tree here: a
-- landing driven by a downloaded patch must operate on a root the machine's
-- owner registered, not on whatever micron happens to sit inside.
landPatch :: String -> FilePath -> String -> String -> String -> FilePath -> IO LandingResult
landPatch collection root gizmo gadget agent patch = do
  landPatchFor Nothing Nothing collection root gizmo gadget agent patch

landDownloadedPatch :: String -> String -> String -> FilePath -> String -> String -> String -> FilePath -> IO LandingResult
landDownloadedPatch interaction patchId collection root gizmo gadget agent patch =
  landPatchFor (Just interaction) (Just patchId) collection root gizmo gadget agent patch

landPatchFor :: Maybe String -> Maybe String -> String -> FilePath -> String -> String -> String -> FilePath -> IO LandingResult
-- LLAMBDA-DESIGN:CONN-MICRON-TRUSTED-ROOT
landPatchFor interaction patchId collection root gizmo gadget agent patch = do
  micron <- micronPath
  present <- doesFileExist micron
  if not present
    then record interaction patchId collection (gizmo ++ "/" ++ gadget) agent False Nothing [] ("micron not found: " ++ micron)
    else do
      -- LLAMBDA-DESIGN:CONN-SPAWN-RESULT
      outcome <- try (runMicronVisible patchId (Cmd.proc micron (micronArguments root gizmo gadget agent patch))) :: IO (Either SomeException (ExitCode, String, String))
      case outcome of
        Left problem -> let (details, summary) = spawnFailureDetails (show problem) in record interaction patchId collection (gizmo ++ "/" ++ gadget) agent False Nothing details summary
        Right (code, out, err) -> recordMicronOutcome interaction patchId collection gizmo gadget agent code (out ++ err)

micronArguments :: FilePath -> String -> String -> String -> FilePath -> [String]
micronArguments root gizmo gadget agent patch = ["--collection-root", root, "receive", gizmo, gadget, agent, patch]

runMicronVisible :: Maybe String -> Cmd.CreateProcess -> IO (ExitCode, String, String)
runMicronVisible patchId spec = do
  progress patchId "micron-spawn" "starting llambda-micron"
  (_, maybeOut, maybeErr, processHandle) <- Cmd.createProcess (Cmd.pipeOutput spec)
  case (maybeOut, maybeErr) of
    (Just outHandle, Just errHandle) -> do
      outDone <- newEmptyMVar
      errDone <- newEmptyMVar
      spoken <- newIORef (0 :: Int)
      _ <- forkFinally (streamMicron spoken patchId "micron-stdout" outHandle) (putMVar outDone)
      _ <- forkFinally (streamMicron spoken patchId "micron-stderr" errHandle) (putMVar errDone)
      pulse <- forkIO (micronPulse patchId spoken 0 (-1))
      code <- Cmd.waitForProcess processHandle
      killThread pulse
      out <- streamText <$> takeMVar outDone
      err <- streamText <$> takeMVar errDone
      progress patchId "micron-exit" ("code=" ++ show code)
      pure (code, out, err)
    _ -> do
      code <- Cmd.waitForProcess processHandle
      progress patchId "micron-exit" ("code=" ++ show code ++ " output pipes unavailable")
      pure (code, "", "")

-- | Say that micron is alive while it is saying nothing itself.
--
-- Landing can sit silent for minutes -- waiting on a submission lock, fetching,
-- amalgamating, compiling -- and the console showed only "starting
-- llambda-micron" for the whole of it, which reads as a hang rather than as
-- work. There is no way from the outside to tell a slow landing from a wedged
-- one, so the run says so itself.
--
-- The line count distinguishes the two cases that matter: silent since the last
-- tick means micron is inside one long step, while a rising count means it is
-- progressing and merely verbose. Ticks stop as soon as the process exits.
micronPulse :: Maybe String -> IORef Int -> Int -> Int -> IO ()
micronPulse patchId spoken elapsed lastSeen = do
  threadDelay 15000000
  let seconds = elapsed + 15
  seen <- readIORef spoken
  progress
    patchId
    "micron-waiting"
    ( show seconds
        ++ "s elapsed; "
        ++ show seen
        ++ " line(s) so far"
        ++ (if seen == lastSeen then "; silent since the last check" else "")
    )
  micronPulse patchId spoken seconds seen

streamMicron :: IORef Int -> Maybe String -> String -> IO.Handle -> IO String
streamMicron spoken patchId stream handle = do
  RW.prepareHandle handle
  collect []
  where
    collect accumulated = do
      ended <- IO.hIsEOF handle
      if ended
        then pure (unlines (reverse accumulated))
        else do
          line <- IO.hGetLine handle
          modifyIORef' spoken (+ 1)
          progress patchId stream line
          collect (line : accumulated)

streamText :: Either SomeException String -> String
streamText outcome = either (\problem -> "connector stream error: " ++ show problem) id outcome

progress :: Maybe String -> String -> String -> IO ()
progress patchId stage detail = do
  now <- getCurrentTime
  let patch = maybe "manual" id patchId
      timestamp = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" now
  RW.putStrLn ("[" ++ timestamp ++ "] patch=" ++ patch ++ " stage=" ++ stage ++ " " ++ detail)

spawnFailureDetails :: String -> ([String], String)
spawnFailureDetails problem = ([problem], "micron could not start: " ++ problem)

recordMicronOutcome :: Maybe String -> Maybe String -> String -> String -> String -> String -> ExitCode -> String -> IO LandingResult
recordMicronOutcome interaction patchId collection gizmo gadget agent code output = do
  let target = gizmo ++ "/" ++ gadget
      landed = micronLanded output
      built = micronBuilt output
  if code == ExitSuccess && built
    then record interaction patchId collection target agent True (Just True) [] "landed and compiled"
    else
      if landed
        then record interaction patchId collection target agent True (Just False) (diagnosticsOf output) ("landed; compilation failed: " ++ failureSummary output)
        else record interaction patchId collection target agent False Nothing (diagnosticsOf output) (landingSummary output)

recordDownloadedFailure :: String -> String -> String -> String -> String -> [String] -> String -> IO LandingResult
recordDownloadedFailure interaction patchId collection target agent diagnostics summary =
  record (Just interaction) (Just patchId) collection target agent False Nothing diagnostics summary

-- Micron owns the post-land build and runs only the gadget named by the patch.
-- Running the collection installer here repeated that build across the whole
-- tree, and the Windows cmd /s quoting turned installer.bat into a literal
-- escaped command name. The connector now classifies Micron's single result.
micronBuilt :: String -> Bool
-- LLAMBDA-DESIGN:CONN-MICRON-CLASSIFY
micronBuilt = isInfixOf "landed and built"

micronLanded :: String -> Bool
micronLanded output =
  micronBuilt output
    || "landed, promoted, and synchronized:" `isInfixOf` output

-- | Where micron lives.
--
-- Beside the connector is the shipped arrangement: the MSIX installs both into
-- one directory. A tree checkout is the fallback, so the same connector works
-- for a developer running out of a collection.
micronPath :: IO FilePath
micronPath = do
  self <- getExecutablePath
  let sibling = takeDirectory self </> "llambda-micron.exe"
  here <- doesFileExist sibling
  if here
    then pure sibling
    else do
      root <- canonicalizePath (takeDirectory self </> ".." </> ".." </> "..")
      pure (root </> "llambda-site.gizmo" </> "llambda-micron.wires" </> "bin" </> "llambda-micron.exe")

-- | Pull the compiler's complaints out of the pretified build output.
--
-- The build pretifier already reduces cabal and GHC to tagged lines, so the
-- diagnostics are read from that vocabulary rather than by parsing raw GHC.
-- Warnings are deliberately excluded: a failed landing should hand back what
-- broke, and a hundred name-shadowing notices would bury it.
-- A landing can fail before a compiler is ever reached -- a missing patch, an
-- unreachable origin, a refused worktree guard -- and those failures carry no
-- pretifier tag at all. Falling back to the plain output keeps the reason
-- legible on the far side instead of handing back an empty diagnostics list.
diagnosticsOf :: String -> [String]
-- LLAMBDA-DESIGN:CONN-DIAGNOSTICS-LIMIT
diagnosticsOf output =
  case take maxDiagnostics [strip line | line <- lines output, isDiagnostic line] of
    [] -> case rawDiagnosticBlocks (lines output) of
      [] -> take maxDiagnostics (reverse (take maxDiagnostics (reverse (plainLines output))))
      raw -> take maxDiagnosticLines raw
    tagged -> tagged

-- | Whole GHC diagnostics, not merely the lines that announce them.
--
-- A GHC error is a block: a @file:line:col: error:@ header followed by indented
-- continuation lines carrying the explanation -- the expected and actual types,
-- the expression at fault. Selecting line by line kept the header and cabal's
-- closing wrapper and discarded precisely the part a reader needs, so a report
-- said an error occurred at 4:21 without ever saying what it was.
--
-- That is not only unhelpful to a person. The mog is given these diagnostics as
-- its whole view of the failure, and with the body filtered out it answered
-- NEEDS-CONTEXT -- correctly, because the context had been removed before it
-- was asked. Preserving the block is what makes the advisory able to say
-- anything at all.
--
-- Indentation delimits the block, which is GHC's own convention: continuation
-- lines are indented and the next unindented line begins something else. The
-- lines keep their leading spaces, because that layout is what separates the
-- expected type from the actual one.
rawDiagnosticBlocks :: [String] -> [String]
rawDiagnosticBlocks = concat . take maxDiagnosticBlocks . collect
  where
    collect [] = []
    collect (line : rest)
      | isRawDiagnostic line =
          let (body, remaining) = span continuation rest
           in (trimEnd line : map trimEnd body) : collect remaining
      | otherwise = collect rest
    continuation candidate = case candidate of
      (leading : _) ->
        isSpace leading
          && not (null (strip candidate))
          -- Cabal indents its progress lines too, so without this the block
          -- runs on into "[ 3 of 12] Compiling ..." and reports the next
          -- module's name as part of this module's error.
          && not (progressLine candidate)
      [] -> False
    progressLine candidate =
      let stripped = strip candidate
       in "[" `isPrefixOf` stripped && "Compiling " `isInfixOf` stripped
    trimEnd = dropWhileEnd isSpace

-- | How many separate errors a report carries.
--
-- A compile usually fails for one reason and reporting the first few is enough
-- to act on; carrying every error of a badly broken build would bloat every
-- result for no gain.
maxDiagnosticBlocks :: Int
maxDiagnosticBlocks = 4

-- | The ceiling on lines across those blocks, so one enormous error -- an
-- instance resolution trace, say -- cannot dominate the payload.
maxDiagnosticLines :: Int
maxDiagnosticLines = 60

plainLines :: String -> [String]
plainLines output =
  [stripped | line <- lines output, let stripped = strip line, not (null stripped)]

isDiagnostic :: String -> Bool
isDiagnostic line =
  any
    (`isPrefixOf` strip line)
    ["wires:cabal:error", "wires:cabal:err-cont", "wires:cabal:failed", "wires:cabal:stderr"]

-- | A raw (untagged) GHC or cabal diagnostic line, for a quarantine compile
-- that never passed through the wires pretifier.
--
-- The quarantine boundary runs the compiler directly rather than through the
-- pretty-printed wires wrapper, so its stderr carries none of the
-- "wires:cabal:*" tags 'isDiagnostic' looks for. Falling all the way back to
-- "the last raw line" then picked up whatever GHC happened to print last --
-- often a bare "|" or ")" from a wrapped type signature -- and the result
-- summary collapsed to that fragment instead of the actual error. Recognising
-- GHC's own "file:line:col: error:" shape and cabal's terminal "Error:" /
-- "Failed to build" lines keeps the real diagnostic instead.
isRawDiagnostic :: String -> Bool
isRawDiagnostic line =
  let stripped = strip line
   in not (null stripped)
        && ( "error:" `isInfixOf` stripped
               || "Error:" `isPrefixOf` stripped
               || "Failed to build" `isInfixOf` stripped
           )

-- | Ten is the house limit on reported errors, so a failure stays readable and
-- cheap to carry, while still showing enough to fix several things at once.
maxDiagnostics :: Int
maxDiagnostics = 10

failureSummary :: String -> String
failureSummary output =
  case [strip line | line <- lines output, "wires:cabal:failed" `isPrefixOf` strip line] of
    (first : _) -> strip first
    [] -> case [strip line | line <- lines output, "Failed to build" `isInfixOf` strip line] of
      (first : _) -> strip first
      [] -> case [strip line | line <- lines output, isRawDiagnostic line] of
        (first : _) -> strip first
        [] -> case plainLines output of
          [] -> "landing failed"
          ls -> last ls

landingSummary :: String -> String
landingSummary output = "landing failed: " ++ failureSummary output

strip :: String -> String
strip = dropWhileEnd isSpace . dropWhile isSpace

record :: Maybe String -> Maybe String -> String -> String -> String -> Bool -> Maybe Bool -> [String] -> String -> IO LandingResult
record = recordWith True

-- | Record a result without asking the mog about it.
--
-- The mog's own advisory is recorded as a result, so that it travels the same
-- encrypted channel as the failure it explains. Its record is a failure too,
-- which would ask the mog to advise on its own advice, and again on that --
-- one live provider turn per round, for ever.
recordAdvisory :: Maybe String -> Maybe String -> String -> String -> String -> Bool -> Maybe Bool -> [String] -> String -> IO LandingResult
recordAdvisory = recordWith False

recordWith :: Bool -> Maybe String -> Maybe String -> String -> String -> String -> Bool -> Maybe Bool -> [String] -> String -> IO LandingResult
recordWith advise interaction patchId collection target agent landOk buildOk diagnostics summary = do
  path <- resultsPath
  createDirectoryIfMissing True (takeDirectory path)
  existing <- readResults
  issued <- issueResultId existing
  now <- getCurrentTime
  let entry =
        LandingResult
          { resultId = issued,
            resultAt = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now,
            resultCollection = collection,
            resultTarget = target,
            resultAgent = agent,
            resultInteraction = interaction,
            resultPatch = patchId,
            resultLandOk = landOk,
            resultBuildOk = buildOk,
            resultOk = landOk && buildOk == Just True,
            resultDiagnostics = diagnostics,
            resultSummary = summary
          }
  appendFile path (BL.unpack (encode entry) ++ "\n")
  progress patchId "result-recorded" ("result=" ++ show issued ++ " summary=" ++ summary)
  case interaction of
    Nothing -> pure ()
    Just interactionId -> do
      progress patchId "message-publish" ("interaction=" ++ interactionId)
      -- The status projection, not the whole entry. The signed message is
      -- stored and shared unencrypted, so anything placed here is readable by
      -- any holder of the share token; the diagnostics belong to the encrypted
      -- results channel and travel there instead. See 'landingStatus'.
      _ <- SignedMessages.leaveMessageFor interactionId "landing-result" (BL.unpack (encode (landingStatus entry)))
      progress patchId "message-ready" ("result=" ++ show issued ++ " waiting for browser collection")
      -- Advise on any failure, not only a failed compile.
      --
      -- The old trigger was buildOk == Just False, which holds only when the
      -- patch landed and then would not build. A landing failure leaves buildOk
      -- unset, so the mog stayed silent for refusals, bad targets and guard
      -- stops -- the failures an agent is least equipped to read, because they
      -- are about this collection's shape rather than about its own code.
      --
      -- Forked, because this is a live provider turn with a five minute ceiling
      -- and the caller holds the download lock for as long as it takes. Blocking
      -- here stalls every later patch behind one slow answer. The advisory is
      -- worth waiting for but nothing is waiting on it.
      when advise $
        unless (resultOk entry) $
          void
            ( forkIO
                ( Mog.adviseCompileFailure
                    (publishMogAdvice interactionId patchId collection target agent)
                    issued
                    patchId
                    summary
                    diagnostics
                )
            )
      pure ()
  pure entry

readResults :: IO [LandingResult]
readResults = do
  path <- resultsPath
  present <- doesFileExist path
  if not present
    then pure []
    else do
      text <- RW.readFileStrict path
      length text `seq` pure ()
      pure [r | line <- lines text, Just r <- [decodeLine line]]

readPendingResults :: IO [LandingResult]
-- LLAMBDA-DESIGN:CONN-SIGNED-PUBLISH
readPendingResults = do
  entries <- readResults
  acknowledged <- readAcknowledged
  filterM publishable [entry | entry <- entries, resultId entry `notElem` acknowledged]
  where
    publishable entry =
      case resultInteraction entry of
        Nothing -> pure True
        Just interaction -> do
          signed <- SignedMessages.ensureLandingResult interaction (resultId entry) (BL.unpack (encode (landingStatus entry)))
          pure (publicationAllowed (resultInteraction entry) signed)

-- | How the mog's advisory reaches the account.
--
-- Recorded as a result rather than published as its own signed message, for
-- two reasons. A signed message is not encrypted, and the advice quotes the
-- diagnostics and proposes edits to this codebase, so it is exactly the kind of
-- content the encrypted channel exists for. And the advice is only meaningful
-- beside the failure it explains, so it carries the original diagnostics with
-- it: one artefact holding the compiler's account and the mog's reading of it,
-- rather than two the reader has to correlate by result id.
--
-- The status that travels in clear still names the patch and says it failed, so
-- a reader without the key learns that advice exists and which landing it
-- belongs to, without any of its content.
publishMogAdvice :: String -> Maybe String -> String -> String -> String -> String -> [String] -> IO ()
publishMogAdvice interactionId patchId collection target agent adviceSummary adviceDiagnostics =
  void (recordAdvisory (Just interactionId) patchId collection target agent False Nothing adviceDiagnostics adviceSummary)

-- | The part of a result that is allowed to travel in clear.
--
-- The signed message is stored and shared unencrypted -- it is signed for
-- authenticity, not sealed for confidentiality -- so whatever it carries is
-- readable by anyone holding the share token. Sending the whole result there
-- put the diagnostics beside the encrypted copy in plaintext, and the weaker
-- channel then defined the actual protection: the AES-GCM work on /results was
-- guarding bytes that were being published in the clear next to it.
--
-- What stays is outcome, not content: which patch, against which target, at
-- what time, and whether it landed and built. That is what a remote reader
-- needs to say "patch 029 failed", and it names nothing about the machine or
-- the code. 'summary' is deliberately excluded even though it reads like a
-- label, because it embeds compiler and tool text -- "gofur install failed
-- for: aws-host/local-connector; see C:\\..." -- and 'diagnostics' is the
-- payload this exists to keep sealed.
--
-- The id is retained because 'landingResultAcknowledged' matches acknowledged
-- messages to results by it.
landingStatus :: LandingResult -> Value
landingStatus r =
  object
    [ "id" .= resultId r,
      "interaction_id" .= resultInteraction r,
      "patch_id" .= resultPatch r,
      "at" .= resultAt r,
      "target" .= resultTarget r,
      "land_ok" .= resultLandOk r,
      "build_ok" .= resultBuildOk r,
      "ok" .= resultOk r
    ]

publicationAllowed :: Maybe String -> Bool -> Bool
publicationAllowed Nothing _ = True
publicationAllowed (Just _) signed = signed

downloadedResultExists :: String -> String -> IO Bool
downloadedResultExists interaction patchId = do
  entries <- readResults
  pure (downloadedResultPresent interaction patchId entries)

-- | Has this patch already been landed successfully?
--
-- Only a success counts. Matching on any recorded result made a failed patch
-- unrepeatable: the failure was itself a result, so re-downloading the same file
-- was treated as already handled and skipped in silence -- no landing, and no
-- report explaining why. A patch refused by the worktree guard could therefore
-- never be retried once the guard was cleared, which is the opposite of what the
-- idempotency check is for. It exists to stop the same work landing twice, not
-- to stop it landing once.
downloadedResultPresent :: String -> String -> [LandingResult] -> Bool
downloadedResultPresent interaction patchId =
  any
    ( \entry ->
        resultInteraction entry == Just interaction
          && resultPatch entry == Just patchId
          && resultOk entry
    )

readAcknowledged :: IO [Int]
readAcknowledged = do
  path <- acknowledgedPath
  present <- doesFileExist path
  if not present
    then pure []
    else do
      text <- RW.readFileStrict path
      length text `seq` pure ()
      pure [value | line <- lines text, [(value, "")] <- [reads line]]

acknowledgeResult :: Int -> IO Bool
-- LLAMBDA-DESIGN:CONN-SIGNED-ACK
acknowledgeResult theId = do
  entries <- readResults
  acknowledged <- readAcknowledged
  case find ((== theId) . resultId) entries of
    Nothing -> pure False
    Just entry -> do
      signed <- case resultInteraction entry of
        Nothing -> pure True
        Just interaction -> SignedMessages.landingResultAcknowledged interaction theId
      if not (ackAllowed entry signed)
        then pure False
        else do
          if theId `elem` acknowledged
            then pure ()
            else do
              path <- acknowledgedPath
              createDirectoryIfMissing True (takeDirectory path)
              appendFile path (show theId ++ "\n")
          pure True

ackAllowed :: LandingResult -> Bool -> Bool
ackAllowed entry signed =
  case resultInteraction entry of
    Nothing -> True
    Just _ -> signed

decodeLine :: String -> Maybe LandingResult
decodeLine line
  | all isSpace line = Nothing
  | otherwise = decode (BL.pack line)

-- | Issue a result id that has never been used before on this machine.
--
-- Deriving the next id from the results still on disk made ids restart at 1
-- whenever the log was cleared, so a fresh result could inherit the
-- acknowledgement of a long-gone one and be treated as already uploaded. It
-- would then never reach the interaction, and nothing would say so.
--
-- The high-water mark is therefore kept in its own file and is deliberately not
-- removed by 'clearResults': forgetting which results existed is fine, reusing
-- their identities is not.
issueResultId :: [LandingResult] -> IO Int
-- LLAMBDA-DESIGN:CONN-RESULT-SEQUENCE
issueResultId existing = do
  path <- sequencePath
  createDirectoryIfMissing True (takeDirectory path)
  recorded <- readSequence path
  let issued = nextResultId recorded existing
  RW.writeFileTextAs path (show issued ++ "\n")
  pure issued

nextResultId :: Int -> [LandingResult] -> Int
nextResultId recorded existing = maximum (0 : recorded : map resultId existing) + 1

readSequence :: FilePath -> IO Int
readSequence path = do
  present <- doesFileExist path
  if not present
    then pure 0
    else do
      text <- RW.readFileStrict path
      length text `seq` pure ()
      pure (case reads (takeWhile (/= '\n') text) of [(value, _)] -> value; _ -> 0)

sequencePath :: IO FilePath
sequencePath = do
  dir <- getXdgDirectory XdgConfig "llambda"
  pure (dir </> "results-sequence.txt")

-- | Forget recorded results. The id sequence deliberately survives, so an id is
-- never handed out twice even across a clear.
clearResults :: IO ()
clearResults = do
  path <- resultsPath
  present <- doesFileExist path
  if present then removeFile path else pure ()
  acknowledged <- acknowledgedPath
  acknowledgedPresent <- doesFileExist acknowledged
  if acknowledgedPresent then removeFile acknowledged else pure ()

renderResult :: LandingResult -> String
renderResult r =
  "["
    ++ show (resultId r)
    ++ "] "
    ++ resultAt r
    ++ " "
    ++ resultTarget r
    ++ " agent "
    ++ resultAgent r
    ++ (if resultOk r then " OK: " else " FAILED: ")
    ++ resultSummary r
    ++ concatMap (\d -> "\n      " ++ d) (resultDiagnostics r)

renderResults :: [LandingResult] -> String
renderResults [] = "No landing results recorded.\n"
renderResults rs = unlines (map renderResult rs)
