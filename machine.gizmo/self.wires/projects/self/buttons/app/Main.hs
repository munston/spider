module Main where

import Control.Monad
import Data.Char
import Data.IORef
import Data.List
import Data.Time.Clock
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import System.Info
import System.IO.Unsafe
import qualified Buttons as ButtonRecord
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd

data Button =
  Button
    { buttonName :: String
    , buttonPath :: FilePath
    , buttonKind :: String
    }
  deriving (Eq, Show)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--clean", target] -> cleanPathOrSequence target
    ("--batch" : targets) -> runBatch targets
    [target] -> runPathOrSequence target Nothing
    [target, destination] ->
      case validateButtonArgument destination of
        Left message -> do
          RW.putStrLn message
          exitWith (ExitFailure 2)
        Right value -> runPathOrSequence target (Just value)
    _ -> do
      RW.putStrLn usageText
      exitWith (ExitFailure 2)

-- | Run ordered phase aggregates in one process. The order is unchanged, but
-- package fingerprints computed during build remain available to install.
runBatch :: [FilePath] -> IO ()
runBatch [] = RW.putStrLn usageText >> exitWith (ExitFailure 2)
runBatch targets = go targets
  where
    go [] = exitSuccess
    go (target : rest) = do
      exists <- doesFileExist target
      if not exists
        then RW.putStrLn ("Path not found: " ++ target) >> exitWith (ExitFailure 1)
        else if lowerExtension target /= ".buttons"
          then RW.putStrLn ("Batch target must be a .buttons sequence: " ++ target) >> exitWith (ExitFailure 2)
          else do
            code <- runSequence target Nothing
            case code of
              ExitSuccess -> go rest
              _ -> exitWith code

runPathOrSequence :: FilePath -> Maybe FilePath -> IO ()
runPathOrSequence target destination = do
  isDir <- doesDirectoryExist target
  isFile <- doesFileExist target
  if isDir
    then do
      sequencePath <- ensureDirectoryButtons target
      code <- runSequence sequencePath destination
      exitWith code
    else if not isFile
      then do
        RW.putStrLn ("Path not found: " ++ target)
        exitWith (ExitFailure 1)
      else
        case lowerExtension target of
          ".buttons" -> do
            code <- runSequence target destination
            exitWith code
          ".button" -> do
            code <- runButtonFileResult target destination
            exitWith code
          ".bat" -> do
            code <- runEndpoint target (maybe [] (:[]) destination)
            exitWith code
          ".exe" -> do
            code <- runEndpoint target (maybe [] (:[]) destination)
            exitWith code
          other -> do
            RW.putStrLn ("Unsupported entry type (must be .bat, .exe, .button or .buttons): " ++ other)
            exitWith (ExitFailure 2)

cleanPathOrSequence :: FilePath -> IO ()
cleanPathOrSequence target = do
  isDir <- doesDirectoryExist target
  isFile <- doesFileExist target
  if isDir
    then do
      sequencePath <- ensureDirectoryButtons target
      cleanSequence sequencePath
    else if not isFile
      then do
        RW.putStrLn ("Path not found: " ++ target)
        exitWith (ExitFailure 1)
      else
        case lowerExtension target of
          ".buttons" -> cleanSequence target
          ".button" -> cleanButtonSkip target
          other -> do
            RW.putStrLn ("Unsupported entry type (must be .button or .buttons): " ++ other)
            exitWith (ExitFailure 2)

listButtons :: IO ()
listButtons = do
  buttons <- discoverButtons
  case buttons of
    [] -> RW.putStrLn "No buttons found."
    _ -> mapM_ printButton buttons

runNamedButton :: String -> IO ()
runNamedButton target = do
  directExists <- doesFileExist target
  if directExists
    then exitWith =<< runButtonPath target
    else do
      buttons <- discoverButtons
      case filter (\button -> buttonName button == target || takeFileName (buttonPath button) == target) buttons of
        [] -> do
          RW.putStrLn ("Button not found: " ++ target)
          RW.putStrLn ""
          listButtons
          exitWith (ExitFailure 1)
        button:_ -> exitWith =<< runButtonPath (buttonPath button)

runButtonPath :: FilePath -> IO ExitCode
runButtonPath path = runButtonPathResult path Nothing

runButtonPathResult :: FilePath -> Maybe FilePath -> IO ExitCode
runButtonPathResult path destination =
  case lowerExtension path of
    ".buttons" -> runSequence path destination
    ".button" -> runButtonFileResult path destination
    ".bat" -> runEndpoint path []
    ".exe" -> runEndpoint path []
    other -> do
      RW.putStrLn ("Unsupported button endpoint extension: " ++ other)
      return (ExitFailure 2)

runButtonFile :: FilePath -> IO ()
runButtonFile path = do
  code <- runButtonFileResult path Nothing
  exitWith code

runButtonFileResult :: FilePath -> Maybe FilePath -> IO ExitCode
runButtonFileResult path destination = do
  contents <- RW.readFileStrict path
  absolutePath <- makeAbsolute path
  case ButtonRecord.parseButtonRecord contents of
    Right record -> do
      let endpoint = ButtonRecord.recordEndpoint record
          argument = ButtonRecord.recordArgument record
      case ButtonRecord.validateButtonRecord record of
        Left message -> RW.putStrLn message >> return (ExitFailure 2)
        Right () -> do
          let finalArgument = applyDestination destination argument
          if null finalArgument
            then do
              RW.putStrLn (".button files must include a non-empty single-argument string.\nUse a .buttons sequence with a direct .bat/.exe line for no-arg entries.")
              return (ExitFailure 1)
            else
              case ButtonRecord.resolveButtonRecord absolutePath (ButtonRecord.ButtonRecord endpoint finalArgument) of
                Left message -> do
                  RW.putStrLn message
                  return (ExitFailure 2)
                Right (candidate, arguments) -> do
                  exists <- doesFileExist candidate
                  if not exists
                    then do
                      RW.putStrLn ("Button endpoint does not exist: " ++ candidate)
                      return (ExitFailure 1)
                    else
                      case lowerExtension candidate of
                        ".bat" -> runEndpoint candidate arguments
                        ".exe" -> runEndpoint candidate arguments
                        "" -> runEndpoint candidate arguments
                        other -> do
                          RW.putStrLn (".button file must name a .bat, .exe, or extensionless executable endpoint, got: " ++ other)
                          return (ExitFailure 2)
    Left message -> do
      RW.putStrLn (message ++ " Path: " ++ path)
      return (ExitFailure 1)

ensureDirectoryButtons :: FilePath -> IO FilePath
ensureDirectoryButtons dir = do
  entries <- listDirectory dir
  numbered <- validateNumberedButtons dir entries
  buttonsExe <- getExecutablePath
  absoluteDir <- makeAbsolute dir
  sequencePath <- makeAbsolute (dir </> "buttons.buttons")
  let generatedSequence = normalise sequencePath
      portableButtonsExe = normalise (makeRelative absoluteDir buttonsExe)
      portableSequence = takeFileName sequencePath
      buttonNames = map snd numbered
  RW.writeFileTextAs generatedSequence (unlines buttonNames)
  RW.writeFileTextAs (normalise (dir </> "run.bat")) (runBatText portableButtonsExe portableSequence)
  RW.writeFileTextAs (normalise (dir </> "clean.bat")) (cleanBatText portableButtonsExe portableSequence)
  return generatedSequence

validateNumberedButtons :: FilePath -> [FilePath] -> IO [(Int, FilePath)]
validateNumberedButtons dir entries = do
  let buttonFiles = filter ((== ".button") . lowerExtension) entries
      buttonsFiles = filter ((== ".buttons") . lowerExtension) entries
      parsed = map parseNumberedButton buttonFiles
      badNames = [name | (name, Nothing) <- zip buttonFiles parsed]
  if null buttonFiles
    then failDirectoryButtons dir "No numbered .button files found."
    else if any (/= "buttons.buttons") buttonsFiles || length buttonsFiles > 1
      then failDirectoryButtons dir ("A buttons directory may contain at most one generated .buttons file named buttons.buttons. Found: " ++ show buttonsFiles)
      else if not (null badNames)
        then failDirectoryButtons dir ("Every .button file must start with a contiguous integer prefix like 01-. Bad entries: " ++ show badNames)
        else do
          let numbered = sortOn fst [(n, name) | Just (n, name) <- parsed]
              expected = [1 .. length numbered]
              actual = map fst numbered
          if actual /= expected
            then failDirectoryButtons dir ("Button prefixes must be contiguous starting at 1. Expected " ++ show expected ++ ", got " ++ show actual ++ ".")
            else return numbered

parseNumberedButton :: FilePath -> Maybe (Int, FilePath)
parseNumberedButton name =
  let (digits, rest) = span isDigit name
  in case rest of
       '-':_ | not (null digits) -> Just (read digits, name)
       _ -> Nothing

failDirectoryButtons :: FilePath -> String -> IO a
failDirectoryButtons dir message = do
  RW.putStrLn ("Invalid buttons directory: " ++ normalise dir)
  RW.putStrLn message
  exitWith (ExitFailure 2)

runBatText :: FilePath -> FilePath -> String
runBatText buttonsExe sequencePath =
  unlines
    [ "@echo off"
    , "setlocal"
    , "if \"%~1\"==\"\" ("
    , "  \"%~dp0" ++ buttonsExe ++ "\" \"%~dp0" ++ sequencePath ++ "\""
    , ") else ("
    , "  \"%~dp0" ++ buttonsExe ++ "\" \"%~dp0" ++ sequencePath ++ "\" \"%~1\""
    , ")"
    , "exit /b %ERRORLEVEL%"
    ]

cleanBatText :: FilePath -> FilePath -> String
cleanBatText buttonsExe sequencePath =
  unlines
    [ "@echo off"
    , "setlocal"
    , "\"%~dp0" ++ buttonsExe ++ "\" --clean \"%~dp0" ++ sequencePath ++ "\""
    , "exit /b %ERRORLEVEL%"
    ]

trim :: String -> String
trim = f . f
  where
    f = reverse . dropWhile (`elem` " \r\n\t")

discoverButtons :: IO [Button]
discoverButtons = do
  currentDir <- getCurrentDirectory
  roots <- filterM doesDirectoryExist [currentDir </> "buttons", currentDir </> ".buttons", currentDir </> "scripts"]
  concat <$> mapM discoverButtonsIn roots

discoverButtonsIn :: FilePath -> IO [Button]
discoverButtonsIn root = do
  entries <- listDirectory root
  fmap concat $
    mapM
      (\entry -> do
        let path = root </> entry
        isDir <- doesDirectoryExist path
        isFile <- doesFileExist path
        if isDir
          then discoverButtonsIn path
          else
            if isFile && lowerExtension path `elem` [".bat", ".exe", ".button", ".buttons"]
              then pure [Button (dropExtension entry) (normalise path) (drop 1 (lowerExtension path))]
              else pure [])
      entries

compactSeqRef :: FilePath -> String
compactSeqRef = takeFileName

emitSeqError :: String -> IO ()
emitSeqError msg = RW.putStrLn msg >> RW.hFlushStdout

runSequence :: FilePath -> Maybe FilePath -> IO ExitCode
runSequence path destination = do
  prepareStageSequence path destination
  contents <- RW.readFileStrict path
  let ls = filter (not . ignoredSequenceLine) $ map trim (lines contents)
      dir = takeDirectory path
  code <- runLines ls dir destination
  case code of
    ExitSuccess -> finalizeStageSequence path destination
    _ -> return ()
  return code

runLines :: [String] -> FilePath -> Maybe FilePath -> IO ExitCode
runLines [] _ _ = return ExitSuccess
runLines (l:ls) dir destination = do
  case parseInlineEndpoint l of
    Just (endpoint, argument) -> do
      let inlinePath = dir </> "inline.button"
          finalArgument = applyDestination destination argument
          persistedRecord = ButtonRecord.ButtonRecord endpoint argument
      case ButtonRecord.validateButtonRecord persistedRecord of
        Left message -> emitSeqError message >> return (ExitFailure 2)
        Right () ->
          case ButtonRecord.resolveButtonRecord inlinePath (ButtonRecord.ButtonRecord endpoint finalArgument) of
            Left message -> emitSeqError message >> return (ExitFailure 2)
            Right (candidate, arguments) -> do
              exists <- doesFileExist candidate
              if not exists
                then do
                  emitSeqError ("inline-missing " ++ compactSeqRef candidate)
                  return (ExitFailure 1)
                else do
                  code <- runInlineEndpoint candidate arguments
                  case code of
                    ExitSuccess -> runLines ls dir destination
                    _ -> do
                      emitSeqError ("failed " ++ compactSeqRef candidate ++ " " ++ show code)
                      return code
    Nothing -> do
      if isAbsolute l
        then do
          emitSeqError ("persisted .buttons entry must be relocatable: " ++ l)
          return (ExitFailure 2)
        else do
          let candidate = normalise (dir </> l)
          exists <- doesFileExist candidate
          if not exists
            then do
              emitSeqError ("missing " ++ compactSeqRef candidate)
              return (ExitFailure 1)
            else do
              shouldSkip <- skipStillFresh candidate
              if shouldSkip
                then runLines ls dir destination
                else do
                  code <- runButtonPathResult candidate destination
                  case code of
                    ExitSuccess -> do
                      _ <- markSkip candidate
                      runLines ls dir destination
                    _ -> do
                      emitSeqError ("failed " ++ compactSeqRef candidate ++ " " ++ show code)
                      return code

runInlineEndpoint :: FilePath -> [String] -> IO ExitCode
runInlineEndpoint candidate arguments =
  case lowerExtension candidate of
    ".buttons" -> runButtonPathResult candidate (argumentDestination arguments)
    ".button" -> runButtonPathResult candidate (argumentDestination arguments)
    ".bat" -> runEndpoint candidate arguments
    ".exe" -> runEndpoint candidate arguments
    "" -> runEndpoint candidate arguments
    other -> do
      RW.putStrLn ("Unsupported inline endpoint extension: " ++ other)
      return (ExitFailure 2)

argumentDestination :: [String] -> Maybe FilePath
argumentDestination [] = Nothing
argumentDestination [value] = Just value
argumentDestination values = Just (unwords values)

splitArguments :: String -> [String]
splitArguments input = go (dropWhile isSpace input) []
  where
    go :: String -> [String] -> [String]
    go [] acc = reverse acc
    go s acc =
      let (arg, rest) = parseArg s
      in go (dropWhile isSpace rest) (arg : acc)

    parseArg :: String -> (String, String)
    parseArg ('"':xs) = parseQuoted xs ""
    parseArg xs       = parseUnquoted xs ""

    parseUnquoted :: String -> String -> (String, String)
    parseUnquoted [] acc = (reverse acc, [])
    parseUnquoted (c:cs) acc
      | isSpace c = (reverse acc, cs)
      | otherwise = parseUnquoted cs (c:acc)

    parseQuoted :: String -> String -> (String, String)
    parseQuoted [] acc = (reverse acc, [])
    parseQuoted ('"':cs) acc = (reverse acc, cs)
    parseQuoted ('\\':'"':cs) acc = parseQuoted cs ('"':acc)
    parseQuoted (c:cs) acc = parseQuoted cs (c:acc)

argumentList :: String -> [String]
argumentList = splitArguments

parseInlineEndpoint :: String -> Maybe (FilePath, String)
parseInlineEndpoint line =
  case reads line of
    [((endpoint, argument), rest)] | all (`elem` " \r\n\t") rest -> Just (endpoint, argument)
    _ -> Nothing

applyDestination :: Maybe FilePath -> String -> String
applyDestination Nothing argument = argument
applyDestination (Just destination) argument =
  replaceAll "{{destination}}" destination argument

replaceAll :: String -> String -> String -> String
replaceAll needle replacement value
  | null needle = value
  | otherwise =
      case splitPrefix needle value of
        Just rest -> replacement ++ replaceAll needle replacement rest
        Nothing ->
          case value of
            [] -> []
            c:cs -> c : replaceAll needle replacement cs

splitPrefix :: String -> String -> Maybe String
splitPrefix [] rest = Just rest
splitPrefix (_:_) [] = Nothing
splitPrefix (p:ps) (x:xs)
  | p == x = splitPrefix ps xs
  | otherwise = Nothing

validateButtonArgument :: FilePath -> Either String FilePath
validateButtonArgument value
  | null value = Left "Button argument must not be empty."
  | value `elem` knownModeArguments = Right value
  | any (`elem` "\r\n\"<>|?*") value = Left ("Button argument contains unsupported characters: " ++ value)
  | take 1 value == "-" = Left ("Button argument must not look like an unsupported option: " ++ value)
  | otherwise = Right value

knownModeArguments :: [String]
knownModeArguments =
  [ "--bootstrap-only"
  , "--dont-exclude-bootstrap"
  ]

prepareStageSequence :: FilePath -> Maybe FilePath -> IO ()
prepareStageSequence path destination =
  case stageGeneratorFor path of
    Nothing -> return ()
    Just exeName -> do
      let root = takeDirectory (takeDirectory path)
          exePath = normalise (root </> "bin" </> exeName)
          args =
            case destination of
              Just mode | mode `elem` knownModeArguments -> ["--generate-buttons", root, mode]
              _ -> ["--generate-buttons", root]
      exists <- doesFileExist exePath
      if exists
        then do
          code <- runEndpoint exePath args
          case code of
            ExitSuccess -> return ()
            _ -> exitWith code
        else return ()

stageGeneratorFor :: FilePath -> Maybe FilePath
stageGeneratorFor path =
  let dirName = takeFileName (takeDirectory path)
      fileName = takeFileName path
  in case (dirName, fileName) of
       (".build", "build.buttons") -> Just (toolExe "garrage")
       (".install", "install.buttons") -> Just (toolExe "gofur")
       (".test", "test.buttons") -> Just (toolExe "wires")
       (".document", "document.buttons") -> Just (toolExe "codfish")
       _ -> Nothing

finalizeStageSequence :: FilePath -> Maybe FilePath -> IO ()
finalizeStageSequence path destination =
  case (takeFileName (takeDirectory path), takeFileName path, destination) of
    (".install", "install.buttons", Just "--bootstrap-only") ->
      provisionBootstrapTools (takeDirectory (takeDirectory path))
    _ -> return ()

provisionBootstrapTools :: FilePath -> IO ()
provisionBootstrapTools root = do
  let binDir = root </> "bin"
      copies =
        [ ("projects" </> "garrage" </> "src" </> "garrage" </> "bin" </> toolExe "garrage", toolExe "garrage")
        , ("projects" </> "gofur" </> "src" </> "gofur" </> "bin" </> toolExe "gofur", toolExe "gofur")
        , ("projects" </> "codfish" </> "src" </> "codfish" </> "bin" </> toolExe "codfish", toolExe "codfish")
        , ("projects" </> "self" </> "wires" </> "bin" </> toolExe "wires", toolExe "wires")
        ]
  createDirectoryIfMissing True binDir
  mapM_ copyTool copies
  where
    copyTool (sourceRelative, targetName) = do
      let source = root </> sourceRelative
          target = root </> "bin" </> targetName
      exists <- doesFileExist source
      if exists
        then do
          copyFile source target
          RW.putStrLn ("provisioned: " ++ normalise target)
          RW.hFlushStdout
        else do
          RW.putStrLn ("missing bootstrap tool: " ++ normalise source)
          exitWith (ExitFailure 1)

skipPath :: FilePath -> FilePath
skipPath path = path ++ ".skip"

skipStillFresh :: FilePath -> IO Bool
skipStillFresh path = do
  let marker = skipPath path
  exists <- doesFileExist marker
  if not exists
    then return False
    else do
      artefactOk <- case buttonInstallArtefact path of
        Nothing -> return True
        Just artefact -> doesFileExist artefact
      if not artefactOk
        then return False
        else do
          -- Freshness is decided by a content fingerprint of the package, not by
          -- modification times. The lander copies whole gadget trees between the
          -- working tree and its lanes, which rewrites every mtime, so changed
          -- sources could arrive looking older than the marker that recorded the
          -- previous build. A button would then be skipped forever and a stale
          -- binary would survive any number of green installs.
          recorded <- readMarkerFingerprint marker
          case recorded of
            -- A legacy marker carries no fingerprint. Treat it as stale once, so
            -- the button runs and records a real fingerprint for next time.
            Nothing -> return False
            Just recordedPrint -> do
              currentPrint <- packageFingerprint (buttonPackageRoot path)
              return (recordedPrint == currentPrint)

buttonInstallArtefact :: FilePath -> Maybe FilePath
buttonInstallArtefact path =
  let fname = map toLower (takeFileName path)
   in if "install" `isInfixOf` fname
        then
          let pkg = buttonPackageRoot path
              root = wiresRootFromButton path
           in Just (root </> "bin" </> toolExe (takeFileName pkg))
        else Nothing

wiresRootFromButton :: FilePath -> FilePath
wiresRootFromButton path =
  let parts = splitDirectories (normalise path)
   in case break (== "projects") parts of
        (before, "projects" : _) -> joinPath before
        _ -> takeDirectory (takeDirectory (buttonPackageRoot path))

buttonPackageRoot :: FilePath -> FilePath
buttonPackageRoot path =
  takeDirectory (takeDirectory path)

packageFilesNewerThan :: UTCTime -> FilePath -> IO Bool
packageFilesNewerThan cutoff root = do
  exists <- doesDirectoryExist root
  if not exists
    then return False
    else do
      entries <- listDirectory root
      fmap or $
        forM entries $ \entry -> do
          let path = root </> entry
          isDir <- doesDirectoryExist path
          isFile <- doesFileExist path
          if ignoredFreshnessEntry entry
            then return False
            else if isDir
              then packageFilesNewerThan cutoff path
              else if isFile
                then do
                  modified <- getModificationTime path
                  return (modified > cutoff)
                else return False

ignoredFreshnessEntry :: FilePath -> Bool
ignoredFreshnessEntry entry =
  entry `elem` [".buttons", "bin", "dist-newstyle", ".wires-verification"]

toolExe :: String -> FilePath
toolExe name =
  if os == "mingw32" then name <.> "exe" else name

markSkip :: FilePath -> IO Bool
markSkip path =
  case lowerExtension path of
    ".button" -> do
      currentPrint <- packageFingerprint (buttonPackageRoot path)
      RW.writeFileTextAs (skipPath path) (fingerprintMarkerPrefix ++ currentPrint ++ "\n")
      return True
    _ -> return False

fingerprintMarkerPrefix :: String
fingerprintMarkerPrefix = "fingerprint "

-- | Read the fingerprint a marker recorded, or Nothing for a legacy marker.
readMarkerFingerprint :: FilePath -> IO (Maybe String)
readMarkerFingerprint marker = do
  text <- RW.readFileStrict marker
  -- readFileStrict already forces the body closed; length is belt-and-braces
  -- before markSkip rewrites the same path on Windows.
  length text `seq` return ()
  let firstLine = takeWhile (/= '\n') text
  return $
    if fingerprintMarkerPrefix `isPrefixOf` firstLine
      then Just (trimFingerprint (drop (length fingerprintMarkerPrefix) firstLine))
      else Nothing

trimFingerprint :: String -> String
trimFingerprint = filter (\c -> not (isSpace c))

-- | Content fingerprint of a package tree, using the same normalisation and
-- hash as garrage's verification stamps so the two agree on what "changed"
-- means.
{-# NOINLINE packageFingerprintCache #-}
packageFingerprintCache :: IORef [(FilePath, String)]
packageFingerprintCache = unsafePerformIO (newIORef [])

packageFingerprint :: FilePath -> IO String
packageFingerprint root = do
  key <- canonicalizePath root
  cached <- readIORef packageFingerprintCache
  case lookup key cached of
    Just fingerprint -> return fingerprint
    Nothing -> do
      files <- collectFingerprintFiles root
      chunks <- mapM (fingerprintChunk root) (sort files)
      let fingerprint = show (hashText (concat chunks))
      atomicModifyIORef' packageFingerprintCache (\entries -> ((key, fingerprint) : entries, ()))
      return fingerprint

collectFingerprintFiles :: FilePath -> IO [FilePath]
collectFingerprintFiles root = do
  exists <- doesDirectoryExist root
  if not exists
    then return []
    else do
      entries <- listDirectory root
      fmap concat $
        forM entries $ \entry ->
          if ignoredFreshnessEntry entry
            then return []
            else do
              let path = root </> entry
              isDir <- doesDirectoryExist path
              isFile <- doesFileExist path
              if isDir
                then collectFingerprintFiles path
                else return [path | isFile]

fingerprintChunk :: FilePath -> FilePath -> IO String
fingerprintChunk root path = do
  text <- RW.readFileStrict path
  length text `seq` return ()
  return (normalise (makeRelative root path) ++ "\n" ++ text ++ "\n")

hashText :: String -> Integer
hashText = foldl hashStep 2166136261

hashStep :: Integer -> Char -> Integer
hashStep value char = ((value * 16777619) + toInteger (fromEnum char)) `mod` 1000000007

cleanSequence :: FilePath -> IO ()
cleanSequence path = do
  RW.putStrLn ("clean-sequence: " ++ normalise path)
  RW.hFlushStdout
  contents <- RW.readFileStrict path
  let ls = filter (not . ignoredSequenceLine) $ map trim (lines contents)
      dir = takeDirectory path
  mapM_ (cleanSequenceEntry dir) ls

cleanSequenceEntry :: FilePath -> String -> IO ()
cleanSequenceEntry dir line =
  case parseInlineEndpoint line of
    Just _ -> return ()
    Nothing -> do
      if isAbsolute line
        then RW.putStrLn ("refusing absolute .buttons clean entry: " ++ line)
        else do
          let candidate = normalise (dir </> line)
          case lowerExtension candidate of
            ".buttons" -> cleanSequence candidate
            _ -> cleanButtonSkip candidate

cleanButtonSkip :: FilePath -> IO ()
cleanButtonSkip path = do
  let marker = skipPath path
  exists <- doesFileExist marker
  if exists
    then do
      removeFile marker
      RW.putStrLn ("removed-skip: " ++ marker)
      RW.hFlushStdout
    else do
      RW.putStrLn ("missing-skip: " ++ marker)
      RW.hFlushStdout

ignoredSequenceLine :: String -> Bool
ignoredSequenceLine value =
  null value || take 1 value == "#"

printButton :: Button -> IO ()
printButton button =
  RW.putStrLn (buttonName button ++ " [" ++ buttonKind button ++ "] " ++ buttonPath button)

lowerExtension :: FilePath -> String
lowerExtension path = map lowerAscii (takeExtension path)

lowerAscii :: Char -> Char
lowerAscii char
  | char >= 'A' && char <= 'Z' = toEnum (fromEnum char + 32)
  | otherwise = char

runEndpoint :: FilePath -> [String] -> IO ExitCode
runEndpoint endpoint args = do
  absoluteEndpoint <- makeAbsolute endpoint
  Cmd.withCreateProcess (Cmd.inDirectory (takeDirectory absoluteEndpoint) (Cmd.proc absoluteEndpoint args)) $ \_ _ _ processHandle ->
    Cmd.waitForProcess processHandle

usageText :: String
usageText =
  unlines
    [ "buttons"
    , "buttons --clean <path.to/.buttons-or-.button>"
    , "buttons <path.to/.buttons-or-.button>"
    , "buttons <path.to/.buttons-or-.button> <destination-filepath>"
    , ""
    , "Invokes a directory, .buttons file (newline-separated endpoint list), or .button file."
    , ".buttons lines may also be inline endpoint pairs: (\"path/to/tool.exe\", \"single argument string\")."
    , "When an argument is supplied, {{destination}} in button arguments is replaced with it."
    , "Known mode arguments such as --bootstrap-only retarget generated root stage .buttons before they run."
    , "Directory targets must contain contiguous numbered .button files starting at 1, e.g. 01-name.button."
    , "Directory targets generate buttons.buttons, run.bat, and clean.bat before running."
    , "--clean removes sibling .button.skip markers without running entries."
    , ".button files contain a Haskell show/read (String, String) pair: (endpoint, argument)."
    , "Endpoints may be .bat, .exe, or extensionless executables such as /bin/bash."
    , "A .button is skipped when a sibling .button.skip marker exists."
    , "Successful .button entries in a .buttons sequence create their .button.skip marker."
    ]
