{-|
Module: Wires.CabalEmit

Unified Cabal invocation choke point for the wires ecosystem.

Contract (slice 1, @build-exe@ profile):

* Process exit codes are the sole authority for success/failure. Emitted
  @wires:cabal:*@ lines are observability only; orchestration must never
  treat an event such as @wires:cabal:end:0@ as proof of success without
  matching the real process exit code.

* @build-exe@ success with @--copy@ writes only @installed tool: <exe>@ per
  unique tool to stdout; all @wires:cabal:*@ lines and copy protocol events go
  to @cabal-events.log@ only. @wires:cabal:copy-failed@ is still emitted on
  stdout when copy fails.

* Unknown cabal/ghc lines are counted, not silently dropped: the stream ends
  with @wires:cabal:unclassified:<n>@.

* Text payloads use tab separation (@kind\\tpayload@) so warnings containing
  colons round-trip without ambiguity. Payload escapes: @\\\\@, @\\t@, @\\n@.

* Warnings are compact tokens, not raw dumps: GHC diagnostics become
  @location|GHC-code|W-flag@ (continuation lines stay in the raw log only);
  cabal @Warning:@ lines become @cabal|text@.

* Raw stdout/stderr (tagged by stream) is always written beside the event log.
-}
module Wires.CabalEmit where

import Control.Exception
import Control.Monad
import Data.Char
import Data.List
import System.Directory
import System.Exit
import System.FilePath
import System.Info
import System.IO
import System.Process

data StreamTag = StdOut | StdErr
  deriving (Eq, Show)

data ClassifyMode = Normal | InWarningBlock | InErrorBlock | InTarballPath
  deriving (Eq, Show)

data GhcWarning = GhcWarning
  { gwLocation :: String,
    gwCode :: String,
    gwFlag :: String
  }
  deriving (Eq, Show)

data ClassifyState = ClassifyState
  { csMode :: ClassifyMode,
    csUnclassified :: Int
  }
  deriving (Eq, Show)

initialClassifyState :: ClassifyState
initialClassifyState = ClassifyState Normal 0

data CabalExecRequest = CabalExecRequest
  { cerWorkDir :: FilePath,
    cerCopies :: [(String, FilePath)],
    cerCabalArgs :: [String],
    cerLogDir :: FilePath
  }
  deriving (Eq, Show)

-- | Authoritative entry point for go-is dispatch: stream events, then exit
-- the whole process with cabal's exit code. Never returns, so the go-is
-- contract of printing a returned summary cannot mask a failure even when
-- exe/Main.hs is regenerated to the generic form.
cabalExecAndExit :: [String] -> IO a
cabalExecAndExit args = cabalExecExitCode args >>= exitWith

-- | Run @cabal-exec build-exe@ and return the process exit code.
cabalExecExitCode :: [String] -> IO ExitCode
cabalExecExitCode args =
  case parseCabalExecArgs args of
    Left message -> hPutStrLn stdout message >> pure (ExitFailure 1)
    Right request -> runBuildExe request

-- | Like 'cabalExecExitCode' but returns a short summary string for REPL use.
cabalExecSummary :: [String] -> IO String
cabalExecSummary args =
  case parseCabalExecArgs args of
    Left message -> pure message
    Right request -> do
      code <- runBuildExe request
      pure (show code)

parseCabalExecArgs :: [String] -> Either String CabalExecRequest
parseCabalExecArgs ("build-only" : workDir : ("--" : cabalTail)) =
  Right
    CabalExecRequest
      { cerWorkDir = normalise workDir,
        cerCopies = [],
        cerCabalArgs = cabalTail,
        cerLogDir = normalise workDir </> ".wires-cabal"
      }
parseCabalExecArgs ("build-only" : _) =
  Left "cabal-exec build-only requires: build-only <work-dir> -- <cabal-args...>"
parseCabalExecArgs ("build-exe" : workDir : rest) = do
  (copies, cabalTail) <- parseCopyFlags rest
  if null copies
    then Left "cabal-exec build-exe requires at least one --copy <exe-base> <dest-bin-dir>"
    else
      let cabalArgs =
            if null cabalTail
              then ["build", "all:exes", "--project-file=cabal.project"]
              else cabalTail
          logDir = normalise workDir </> ".wires-cabal"
       in Right
            CabalExecRequest
              { cerWorkDir = workDir,
                cerCopies = copies,
                cerCabalArgs = cabalArgs,
                cerLogDir = logDir
              }
parseCabalExecArgs _ =
  Left
    ( unlines
        [ "usage: wires.exe cabal-exec build-only <work-dir> -- <cabal-args...>"
        , "       wires.exe cabal-exec build-exe <work-dir> --copy <exe-base> <dest-bin-dir> [--copy ...] [-- <cabal-args...>]"
        , "  exit codes are authoritative; wires:cabal:* events are observability only"
        ]
    )

-- Collect repeated --copy pairs; "--" ends flag parsing and passes the rest
-- through to cabal verbatim.
parseCopyFlags :: [String] -> Either String ([(String, FilePath)], [String])
parseCopyFlags = go []
  where
    go acc ("--copy" : exeBase : destBin : rest) = go ((exeBase, destBin) : acc) rest
    go acc ("--" : rest) = Right (reverse acc, rest)
    go acc [] = Right (reverse acc, [])
    go _ (unexpected : _) =
      Left ("cabal-exec build-exe: unexpected argument " ++ unexpected)

runBuildExe :: CabalExecRequest -> IO ExitCode
runBuildExe request = do
  createDirectoryIfMissing True (cerLogDir request)
  let rawPath = cerLogDir request </> "cabal-raw.log"
      eventPath = cerLogDir request </> "cabal-events.log"
      hasCopies = not (null (cerCopies request))
      beginTag =
        if hasCopies
          then "wires:cabal:begin:build-exe"
          else "wires:cabal:begin:build-only"
  when (not hasCopies) $ emitLine beginTag
  (exitCode, out, err, taggedLines) <- runCabalTagged (cerWorkDir request) (cerCabalArgs request)
  writeFile rawPath (renderRawLog taggedLines)
  let (finalState, events) = classifyBuildExeTagged taggedLines
      footer =
        [ "wires:cabal:unclassified:" ++ show (csUnclassified finalState),
          "wires:cabal:end:" ++ showProcessExit exitCode
        ]
      fullLog = beginTag : events ++ footer
  writeFile eventPath (renderEvents fullLog)
  case exitCode of
    ExitSuccess ->
      if hasCopies
        then do
          copyResult <- tryCopyBuiltExes request
          case copyResult of
            Left message -> do
              emitLine ("wires:cabal:copy-failed\t" ++ encodePayload message)
              mapM_ emitLine (filter emitCabalEvent footer)
              pure (ExitFailure 1)
            Right artefacts -> do
              when (not (null artefacts)) $
                appendFile eventPath ("\n" ++ renderEvents (copySuccessEvents artefacts))
              mapM_ emitLine (map installedToolLine (uniqueExeBases (cerCopies request)))
              pure ExitSuccess
        else do
          mapM_ emitLine (filter emitCabalEvent events)
          mapM_ emitLine (filter emitCabalEvent footer)
          pure ExitSuccess
    ExitFailure _ -> do
      let visible = filter emitCabalEvent events
          stderrDump = stderrFailureEvents err
          stdoutDump = stdoutFailureEvents out
          diagTail = failureDiagnosticTailEvents taggedLines visible stderrDump stdoutDump
      mapM_ emitLine visible
      mapM_ emitLine stderrDump
      when (null stderrDump) $ mapM_ emitLine stdoutDump
      mapM_ emitLine diagTail
      when (null (filter emitFailureEvent visible) && null stderrDump && null stdoutDump) $
        mapM_ emitLine (failureTailEvents taggedLines finalState)
      emitLine ("wires:cabal:raw-log\t" ++ encodePayload (normalise rawPath))
      mapM_ emitLine (filter emitCabalEvent footer)
      pure exitCode

showProcessExit :: ExitCode -> String
showProcessExit ExitSuccess = "0"
showProcessExit (ExitFailure n) = show n

emitLine :: String -> IO ()
emitLine line = do
  hPutStrLn stdout line
  hFlush stdout

emitCabalEvent :: String -> Bool
emitCabalEvent line =
  not ("wires:cabal:noise\t" `isPrefixOf` line)

-- On failure, surface diagnostics and phase markers; routine progress noise stays
-- in the raw log only.
emitFailureEvent :: String -> Bool
emitFailureEvent line =
  any (`isPrefixOf` line) failureEventPrefixes

failureEventPrefixes :: [String]
failureEventPrefixes =
  [ "wires:cabal:error\t",
    "wires:cabal:err-cont\t",
    "wires:cabal:failed\t",
    "wires:cabal:warning\t",
    "wires:cabal:compiling\t",
    "wires:cabal:linking\t",
    "wires:cabal:building",
    "wires:cabal:building-lib\t",
    "wires:cabal:building-exe\t",
    "wires:cabal:preprocessing\t"
  ]

failureTailEvents :: [(StreamTag, String)] -> ClassifyState -> [String]
failureTailEvents taggedLines finalState =
  if null taggedLines
    then
      [ eventText
          "hint"
          "cabal produced no captured output (store lock or stale wires.exe); see .wires-cabal/cabal-raw.log beside the project"
      ]
    else
      take 24 (map (eventText "noise-tail") (map snd taggedLines))
        ++ [ eventText
               "hint"
               ( "unclassified tail; see "
                   ++ show (csUnclassified finalState)
                   ++ " unclassified lines in cabal-raw.log"
               )
           ]

runCabalTagged :: FilePath -> [String] -> IO (ExitCode, String, String, [(StreamTag, String)])
runCabalTagged workDir cabalArgs = do
  cabalExe <- resolveCabalExe
  let processSpec =
        (proc cabalExe cabalArgs)
          { cwd = Just workDir,
            std_out = CreatePipe,
            std_err = CreatePipe
          }
  (exitCode, out, err) <- readCreateProcessWithExitCode processSpec ""
  let outLines = splitProcessLines out
      errLines = splitProcessLines err
      taggedLines =
        map (\line -> (StdOut, line)) outLines
          ++ map (\line -> (StdErr, line)) errLines
  pure (exitCode, out, err, taggedLines)

splitProcessLines :: String -> [String]
splitProcessLines =
  filter (not . null . trim) . map (trim . filter (/= '\r')) . lines

stderrFailureEvents :: String -> [String]
stderrFailureEvents err =
  map (eventText "stderr") (filter diagnosticLine (splitProcessLines err))

stdoutFailureEvents :: String -> [String]
stdoutFailureEvents out =
  map (eventText "stdout-diag") (filter diagnosticLine (splitProcessLines out))

failureDiagnosticTailEvents :: [(StreamTag, String)] -> [String] -> [String] -> [String] -> [String]
failureDiagnosticTailEvents taggedLines visible stderrDump stdoutDump =
  if hasSpecificDiagnostic visible stderrDump stdoutDump
    then []
    else
      map (eventText "diag-tail" . renderTaggedDiagnosticLine) $
        takeLast 40 $
          filter (not . ignorableDiagnosticTailLine . snd) taggedLines

hasSpecificDiagnostic :: [String] -> [String] -> [String] -> Bool
hasSpecificDiagnostic visible stderrDump stdoutDump =
  any specificEvent (visible ++ stderrDump ++ stdoutDump)

specificEvent :: String -> Bool
specificEvent event
  | "wires:cabal:err-cont\t" `isPrefixOf` event = True
  | "wires:cabal:warning\t" `isPrefixOf` event = True
  | otherwise =
      let payload = dropEventPrefix event
       in not (genericCabalFailure payload)
            && ( isGhcDiagnosticPhrase payload
                   || isGhcSourceContextLine payload
               )

dropEventPrefix :: String -> String
dropEventPrefix event =
  case break (== '\t') event of
    (_, '\t' : payload) -> payload
    _ -> event

genericCabalFailure :: String -> Bool
genericCabalFailure payload =
  "Error: [Cabal-" `isPrefixOf` trim payload
    || "Failed to build " `isPrefixOf` trim payload
    || "cabal: Failed to build " `isPrefixOf` trim payload

renderTaggedDiagnosticLine :: (StreamTag, String) -> String
renderTaggedDiagnosticLine (tag, line) = streamName tag ++ "|" ++ line

streamName :: StreamTag -> String
streamName StdOut = "stdout"
streamName StdErr = "stderr"

ignorableDiagnosticTailLine :: String -> Bool
ignorableDiagnosticTailLine line =
  let t = trim line
   in null t
        || "Build profile:" `isPrefixOf` t
        || "In order, the following will be built" `isPrefixOf` t
        || "Configuration is affected by" `isPrefixOf` t

takeLast :: Int -> [a] -> [a]
takeLast n xs = drop (length xs - min n (length xs)) xs

diagnosticLine :: String -> Bool
diagnosticLine line =
  let t = trim line
   in not (null t)
        && ( isErrorLine t
               || isWarningLine t
               || "Failed" `isPrefixOf` t
               || "error:" `isPrefixOf` t
               || "warning:" `isPrefixOf` t
               || isBlockContinuation t
               || isGhcSourceContextLine t
               || isGhcDiagnosticPhrase t
           )

resolveCabalExe :: IO FilePath
resolveCabalExe = do
  found <- findExecutable "cabal"
  pure (maybe "cabal" id found)

renderRawLog :: [(StreamTag, String)] -> String
renderRawLog =
  unlines . map (\(tag, line) -> showStream tag ++ "\t" ++ line)
  where
    showStream StdOut = "stdout"
    showStream StdErr = "stderr"

classifyBuildExeLog :: [String] -> [String]
classifyBuildExeLog rawLines =
  snd (classifyBuildExeTagged (map (\line -> (StdOut, line)) rawLines))

classifyBuildExeSummary :: [String] -> (Int, [String])
classifyBuildExeSummary rawLines =
  let (st, ev) = classifyBuildExeTagged (map (\l -> (StdOut, l)) rawLines)
   in (csUnclassified st, ev)

classifyBuildExeStreams :: [(StreamTag, String)] -> (Int, [String])
classifyBuildExeStreams tagged =
  let (st, ev) = classifyBuildExeTagged tagged
   in (csUnclassified st, ev)

classifyBuildExeTagged :: [(StreamTag, String)] -> (ClassifyState, [String])
classifyBuildExeTagged tagged =
  foldl' step (initialClassifyState, []) tagged
  where
    step (st, acc) item =
      let (st', ev) = classifyTagged st item
       in (st', acc ++ ev)

classifyTagged :: ClassifyState -> (StreamTag, String) -> (ClassifyState, [String])
classifyTagged state (_tag, line) =
  let trimmed = trim line
   in if null trimmed
        then (state, [])
        else case csMode state of
          InWarningBlock ->
            if isBlockContinuation line
              then (state, [])
              else
                let (st, ev) = classifySingleLine (state {csMode = Normal}) trimmed
                 in (st, ev)
          InErrorBlock ->
            if isCabalProgressLine trimmed && not (isGhcErrorHeader trimmed)
              then
                let (st, ev) = classifySingleLine (state {csMode = Normal}) trimmed
                 in (st, ev)
              else if isGhcErrorHeader trimmed
                then (state, [eventText "error" line])
              else (state, [eventText "err-cont" line])
          InTarballPath ->
            (state {csMode = Normal}, [])
          Normal ->
            classifySingleLine state trimmed

classifySingleLine :: ClassifyState -> String -> (ClassifyState, [String])
classifySingleLine state line
  | "Wrote tarball" `isPrefixOf` line =
      (state {csMode = InTarballPath}, [])
  | "Copying '" `isPrefixOf` line =
      (state, [])
  | "Resolving dependencies" `isPrefixOf` line =
      (state, ["wires:cabal:resolving"])
  | "Build profile:" `isPrefixOf` line =
      (state, [eventText "profile" (trim (drop (length "Build profile:") line))])
  | "Configuring " `isPrefixOf` line =
      (state, [eventText "configuring" (packageToken (drop (length "Configuring ") line))])
  | "Preprocessing " `isPrefixOf` line =
      (state, [eventText "preprocessing" (drop (length "Preprocessing ") line)])
  | "Building library for " `isPrefixOf` line =
      (state, [eventText "building-lib" (drop (length "Building library for ") line)])
  | "Building executable " `isPrefixOf` line =
      (state, [eventText "building-exe" (drop (length "Building executable ") line)])
  | "Building " `isPrefixOf` line =
      (state, [eventText "building" (drop (length "Building ") line)])
  | "[1 of " `isPrefixOf` line || "[" `isPrefixOf` line && " of " `isInfixOf` line && " Compiling " `isInfixOf` line =
      (state, [eventText "compiling" line])
  | "Linking " `isPrefixOf` line =
      (state, [eventText "linking" (drop (length "Linking ") line)])
  | "Up to date" `isPrefixOf` line =
      (state, ["wires:cabal:up-to-date"])
  | "Completed" `isPrefixOf` line =
      (state, [eventText "completed" line])
  | "Failed" `isPrefixOf` line || "cabal: Failed" `isInfixOf` line =
      (state, [eventText "failed" line])
  | isWarningLine line =
      (state {csMode = InWarningBlock}, [eventText "warning" (compactWarningPayload line)])
  | isErrorLine line =
      (state {csMode = InErrorBlock}, [eventText "error" line])
  | otherwise =
      (state {csUnclassified = csUnclassified state + 1}, [eventText "noise" line])

isWarningLine :: String -> Bool
isWarningLine line =
  parseGhcWarning line /= Nothing
    || cabalWarningText line /= Nothing

cabalWarningText :: String -> Maybe String
cabalWarningText line =
  let t = trim line
   in if "Warning:" `isPrefixOf` t
        then Just (trim (drop (length "Warning:") t))
        else Nothing

compactWarningPayload :: String -> String
compactWarningPayload line =
  case parseGhcWarning line of
    Just ghc ->
      intercalate
        "|"
        [ gwLocation ghc
        , if null (gwCode ghc) then "-" else gwCode ghc
        , if null (gwFlag ghc) then "-" else gwFlag ghc
        ]
    Nothing ->
      case cabalWarningText line of
        Just text -> "cabal|" ++ text
        Nothing -> trim line

parseGhcWarning :: String -> Maybe GhcWarning
parseGhcWarning line =
  case breakSubstring ": warning:" line of
    Nothing -> Nothing
    Just (locPart, rest) ->
      case parseLineColLocation locPart of
        Nothing -> Nothing
        Just location ->
          let (code, flag) = extractGhcDiagnosticCodes rest
           in Just GhcWarning {gwLocation = location, gwCode = code, gwFlag = flag}

parseLineColLocation :: String -> Maybe String
parseLineColLocation locPart =
  case reverse (splitColon locPart) of
    col : lineNo : rest
      | not (null col), not (null lineNo), all isDigit col, all isDigit lineNo ->
          Just (canonicalPath (intercalate ":" (reverse rest)) ++ ":" ++ lineNo ++ ":" ++ col)
    _ -> Nothing

canonicalPath :: FilePath -> String
canonicalPath =
  map (\c -> if c == '\\' then '/' else c) . normalise

extractGhcDiagnosticCodes :: String -> (String, String)
extractGhcDiagnosticCodes rest =
  let code =
        case breakSubstring "[GHC-" rest of
          Nothing -> ""
          Just (_, after) ->
            case span (\c -> c /= ']') after of
              (digits, ']' : _) -> "GHC-" ++ digits
              _ -> ""
      flag =
        case breakSubstring "[-W" rest of
          Nothing -> ""
          Just (_, after) ->
            case span (\c -> c /= ']') after of
              (name, ']' : _) -> "W" ++ name
              _ -> ""
   in (code, flag)

breakSubstring :: String -> String -> Maybe (String, String)
breakSubstring needle haystack =
  case findSubstring needle haystack of
    Nothing -> Nothing
    Just idx ->
      let (before, after) = splitAt idx haystack
       in Just (before, drop (length needle) after)

findSubstring :: String -> String -> Maybe Int
findSubstring needle haystack = go 0
  where
    go idx
      | idx + length needle > length haystack = Nothing
      | needle `isPrefixOf` drop idx haystack = Just idx
      | otherwise = go (idx + 1)

splitColon :: String -> [String]
splitColon = go []
  where
    go acc [] = reverse acc
    go acc str =
      case break (== ':') str of
        (chunk, ':' : rest) -> go (chunk : acc) rest
        (chunk, _) -> reverse (chunk : acc)

isErrorLine :: String -> Bool
isErrorLine line =
  ": error:" `isInfixOf` line
    || "Error:" `isPrefixOf` trim line
    || "error:" `isPrefixOf` trim line

isBlockContinuation :: String -> Bool
isBlockContinuation line =
  case line of
    (' ' : _) -> True
    ('\t' : _) -> True
    _ ->
      case trim line of
        '|' : _ -> True
        '?' : _ -> True
        _ -> isGhcSourceContextLine line || isGhcDiagnosticPhrase line

isCabalProgressLine :: String -> Bool
isCabalProgressLine line =
  any (`isPrefixOf` line)
    [ "Wrote tarball"
    , "Copying '"
    , "Resolving dependencies"
    , "Build profile:"
    , "Configuring "
    , "Preprocessing "
    , "Building library for "
    , "Building executable "
    , "Building "
    , "Linking "
    , "Up to date"
    , "Completed"
    , "Failed"
    ]
    || ("[" `isPrefixOf` line && " of " `isInfixOf` line && " Compiling " `isInfixOf` line)
    || isWarningLine line

isGhcErrorHeader :: String -> Bool
isGhcErrorHeader line =
  isErrorLine line && not (genericCabalFailure line)

isGhcDiagnosticPhrase :: String -> Bool
isGhcDiagnosticPhrase line =
  let t = trim line
   in any (`isPrefixOf` t)
        [ "Ambiguous occurrence"
        , "It could refer to"
        , "Couldn't match"
        , "Not in scope"
        , "Variable not in scope"
        , "No instance for"
        , "In the expression"
        , "In an equation for"
        , "In the import declaration"
        , "In the pattern"
        , "In a stmt"
        , "In a case alternative"
        , "When checking"
        , "When deriving"
        , "When expanding"
        , "When solving"
        , "Perhaps you meant"
        , "Possible cause:"
        , "Suggested fix"
        , "either `"
        , "imported from `"
        , "defined at "
        , "bound at "
        , "Pattern match"
        , "Type family"
        ]
        || "?" `isInfixOf` t

-- GHC prints caret blocks as @N | source@ after the bullet list.
isGhcSourceContextLine :: String -> Bool
isGhcSourceContextLine line =
  case break (== '|') (trim line) of
    (digits, '|' : _) -> not (null digits) && all isDigit digits
    _ -> False

eventText :: String -> String -> String
eventText kind payload = "wires:cabal:" ++ kind ++ "\t" ++ encodePayload payload

encodePayload :: String -> String
encodePayload = concatMap encodeChar
  where
    encodeChar '\\' = "\\\\"
    encodeChar '\t' = "\\t"
    encodeChar '\n' = "\\n"
    encodeChar c = [c]

renderEvents :: [String] -> String
renderEvents = unlines

copySuccessEvents :: [FilePath] -> [String]
copySuccessEvents artefacts =
  map (\artefact -> eventText "artefact" (normalise artefact)) artefacts

uniqueExeBases :: [(String, FilePath)] -> [String]
uniqueExeBases = go []
  where
    go seen [] = reverse seen
    go seen ((base, _) : rest)
      | base `elem` seen = go seen rest
      | otherwise = go (base : seen) rest

installedToolLine :: String -> String
installedToolLine base = "installed tool: " ++ toolExe base

-- One cabal build, then one copy per requested pair; the first missing built
-- exe aborts with Left so a partial install cannot be reported as success.
tryCopyBuiltExes :: CabalExecRequest -> IO (Either String [FilePath])
tryCopyBuiltExes request = go (cerCopies request) []
  where
    go [] done = pure (Right (reverse done))
    go ((exeBase, destBin) : rest) done = do
      source <- findBuiltExe (cerWorkDir request) exeBase
      case source of
        Nothing ->
          pure
            ( Left
                ( "cabal list-bin did not resolve exe:"
                    ++ exeBase
                    ++ " from "
                    ++ cerWorkDir request
                )
            )
        Just builtPath -> do
          let dest = destBin </> toolExe exeBase
          copied <- try (copyWithParkRetry builtPath dest) :: IO (Either SomeException ())
          case copied of
            Left err ->
              pure
                ( Left
                    ( "failed to copy "
                        ++ builtPath
                        ++ " to "
                        ++ dest
                        ++ ": "
                        ++ displayException err
                    )
                )
            Right () -> go rest (dest : done)

copyWithParkRetry :: FilePath -> FilePath -> IO ()
copyWithParkRetry source dest = do
  createDirectoryIfMissing True (takeDirectory dest)
  attempt <- try (copyFile source dest) :: IO (Either SomeException ())
  case attempt of
    Right () -> pure ()
    Left _ -> do
      _ <- parkTargetAside dest
      copyFile source dest

parkTargetAside :: FilePath -> IO FilePath
parkTargetAside path = do
  exists <- doesFileExist path
  if not exists
    then pure path
    else freeAsideName path 0

freeAsideName :: FilePath -> Int -> IO FilePath
freeAsideName base n = do
  let candidate = base ++ ".old" ++ (if n == 0 then "" else show n)
  taken <- doesFileExist candidate
  if taken then freeAsideName base (n + 1) else do
    renameFile base candidate
    pure candidate

findBuiltExe :: FilePath -> String -> IO (Maybe FilePath)
findBuiltExe workDir exeBase = do
  cabalExe <- resolveCabalExe
  let spec =
        (proc cabalExe ["list-bin", "exe:" ++ exeBase, "--project-file=cabal.project"])
          {cwd = Just workDir}
  (code, out, _) <- readCreateProcessWithExitCode spec ""
  case code of
    ExitFailure _ -> pure Nothing
    ExitSuccess -> firstExistingPath workDir (reverse (splitProcessLines out))

firstExistingPath :: FilePath -> [FilePath] -> IO (Maybe FilePath)
firstExistingPath _ [] = pure Nothing
firstExistingPath workDir (rawPath : paths) = do
  let path =
        if isRelative rawPath
          then workDir </> rawPath
          else rawPath
  exists <- doesFileExist path
  if exists
    then pure (Just (normalise path))
    else firstExistingPath workDir paths

toolExe :: String -> FilePath
toolExe name =
  if os == "mingw32" then name <.> "exe" else name

packageToken :: String -> String
packageToken raw =
  let trimmed = trim raw
   in if "..." `isSuffixOf` trimmed
        then take (length trimmed - 3) trimmed
        else takeWhile (/= ' ') trimmed

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
