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

import Data.Aeson
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Char
import Data.List
import Data.Time.Clock
import Data.Time.Format
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.Process
import qualified SignedMessages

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
landPatchFor interaction patchId collection root gizmo gadget agent patch = do
  micron <- micronPath
  present <- doesFileExist micron
  if not present
    then record interaction patchId collection (gizmo ++ "/" ++ gadget) agent False Nothing [] ("micron not found: " ++ micron)
    else do
      (code, out, err) <-
        readCreateProcessWithExitCode
          (proc micron ["--collection-root", root, "land", gizmo, gadget, agent, patch])
          ""
      let output = out ++ err
          target = gizmo ++ "/" ++ gadget
      if code /= ExitSuccess
        then record interaction patchId collection target agent False Nothing (diagnosticsOf output) (landingSummary output)
        else buildAfterLanding interaction patchId collection root target agent

recordDownloadedFailure :: String -> String -> String -> String -> String -> [String] -> String -> IO LandingResult
recordDownloadedFailure interaction patchId collection target agent diagnostics summary =
  record (Just interaction) (Just patchId) collection target agent False Nothing diagnostics summary

buildAfterLanding :: Maybe String -> Maybe String -> String -> FilePath -> String -> String -> IO LandingResult
buildAfterLanding interaction patchId collection root target agent = do
  let installer = root </> "installer.bat"
  present <- doesFileExist installer
  if not present
    then record interaction patchId collection target agent True (Just False) ["installer not found: " ++ installer] "landed; compilation could not start"
    else do
      (code, out, err) <-
        readCreateProcessWithExitCode
          (proc "cmd.exe" ["/d", "/s", "/c", "installer.bat"]) {cwd = Just root}
          ""
      let output = out ++ err
          built = code == ExitSuccess
      record
        interaction
        patchId
        collection
        target
        agent
        True
        (Just built)
        (if built then [] else diagnosticsOf output)
        (if built then "landed and compiled" else "landed; compilation failed: " ++ failureSummary output)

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
diagnosticsOf output =
  case take maxDiagnostics [strip line | line <- lines output, isDiagnostic line] of
    [] -> take maxDiagnostics (reverse (take maxDiagnostics (reverse (plainLines output))))
    tagged -> tagged

plainLines :: String -> [String]
plainLines output =
  [stripped | line <- lines output, let stripped = strip line, not (null stripped)]

isDiagnostic :: String -> Bool
isDiagnostic line =
  any
    (`isPrefixOf` strip line)
    ["wires:cabal:error", "wires:cabal:err-cont", "wires:cabal:failed", "wires:cabal:stderr"]

-- | Ten is the house limit on reported errors, so a failure stays readable and
-- cheap to carry, while still showing enough to fix several things at once.
maxDiagnostics :: Int
maxDiagnostics = 10

failureSummary :: String -> String
failureSummary output =
  case [strip line | line <- lines output, "wires:cabal:failed" `isPrefixOf` strip line] of
    (first : _) -> strip first
    [] -> case plainLines output of
      [] -> "landing failed"
      ls -> last ls

landingSummary :: String -> String
landingSummary output = "landing failed: " ++ failureSummary output

strip :: String -> String
strip = dropWhileEnd isSpace . dropWhile isSpace

record :: Maybe String -> Maybe String -> String -> String -> String -> Bool -> Maybe Bool -> [String] -> String -> IO LandingResult
record interaction patchId collection target agent landOk buildOk diagnostics summary = do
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
  case interaction of
    Nothing -> pure ()
    Just interactionId -> do
      _ <- SignedMessages.leaveMessageFor interactionId "landing-result" (BL.unpack (encode entry))
      pure ()
  pure entry

readResults :: IO [LandingResult]
readResults = do
  path <- resultsPath
  present <- doesFileExist path
  if not present
    then pure []
    else do
      text <- readFile path
      length text `seq` pure ()
      pure [r | line <- lines text, Just r <- [decodeLine line]]

readPendingResults :: IO [LandingResult]
readPendingResults = do
  entries <- readResults
  acknowledged <- readAcknowledged
  pure [entry | entry <- entries, resultId entry `notElem` acknowledged]

readAcknowledged :: IO [Int]
readAcknowledged = do
  path <- acknowledgedPath
  present <- doesFileExist path
  if not present
    then pure []
    else do
      text <- readFile path
      length text `seq` pure ()
      pure [value | line <- lines text, [(value, "")] <- [reads line]]

acknowledgeResult :: Int -> IO Bool
acknowledgeResult theId = do
  entries <- readResults
  acknowledged <- readAcknowledged
  if theId `notElem` map resultId entries
    then pure False
    else do
      if theId `elem` acknowledged
        then pure ()
        else do
          path <- acknowledgedPath
          createDirectoryIfMissing True (takeDirectory path)
          appendFile path (show theId ++ "\n")
      pure True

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
issueResultId existing = do
  path <- sequencePath
  createDirectoryIfMissing True (takeDirectory path)
  recorded <- readSequence path
  let highest = maximum (0 : recorded : map resultId existing)
      issued = highest + 1
  writeFile path (show issued ++ "\n")
  pure issued

readSequence :: FilePath -> IO Int
readSequence path = do
  present <- doesFileExist path
  if not present
    then pure 0
    else do
      text <- readFile path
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
