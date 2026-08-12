module GizmoRuntime.Generation where

import Control.Exception
import Control.Monad
import Data.Char
import Data.List
import Data.Maybe
import GizmoRuntime.BinSurface
import GizmoRuntime.CabalProject
import GizmoRuntime.Model
import GizmoRuntime.Onepush
import GizmoRuntime.InstallFreshness
import GizmoRuntime.Programs
import System.Directory
import System.Environment
import System.Exit
import System.IO
import System.FilePath
import qualified ReadWriteAndType as RW

runGrantedProgram :: Gizmo -> Gadget -> GadgetName -> String -> [String] -> IO ()
runGrantedProgram source consumer consumerName program args = do
  resolution <- resolveProgram source consumerName (ExeName program) >>= either fail pure
  absoluteProgram <- makeAbsolute (resolvedPath resolution)
  absoluteWorkdir <- makeAbsolute (gadgetRoot consumer)
  code <- runProgram absoluteProgram absoluteWorkdir args
  case code of
    ExitSuccess -> pure ()
    ExitFailure n -> fail (program ++ " exited with code " ++ show n)

junctionButtons :: FilePath -> String -> FilePath -> IO ()
junctionButtons auth gadget wiresRoot = do
  g <- load auth
  runtime <- resolveProgram g (GadgetName gadget) (ExeName "gizmo-runtime") >>= either fail pure
  runtimeExe <- makeAbsolute (resolvedPath runtime)
  authPath <- makeAbsolute auth
  rootPath <- makeAbsolute wiresRoot
  buttonFiles <- findButtonFiles rootPath
  forM_ buttonFiles (rewriteButtonFile runtimeExe authPath gadget rootPath)

findButtonFiles :: FilePath -> IO [FilePath]
findButtonFiles root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else do
      entries <- listDirectory root
      fmap concat $
        forM entries $ \entry -> do
          let path = root </> entry
          isDir <- doesDirectoryExist path
          isFile <- doesFileExist path
          if isDir
            then findButtonFiles path
            else pure [path | isFile && takeExtension path == ".button"]

rewriteButtonFile :: FilePath -> FilePath -> String -> FilePath -> FilePath -> IO ()
rewriteButtonFile runtimeExe auth gadget wiresRoot path = do
  text <- RW.readFileStrict path
  case reads text of
    [((endpoint, argument), rest)] | all (`elem` " \r\n\t") rest ->
      case rewriteButtonContent runtimeExe auth gadget wiresRoot endpoint argument of
        Nothing -> pure ()
        Just rewritten ->
          let entry = rewritten ++ "\n"
           in when (text /= entry) (RW.writeFileTextAs path entry)
    _ -> pure ()

-- Junction a local tool button through gizmo-runtime, or refresh an already
-- junctioned button whose baked runtime path went stale (e.g. projects/host ? bin).
rewriteButtonContent :: FilePath -> FilePath -> String -> FilePath -> FilePath -> String -> Maybe String
rewriteButtonContent runtimeExe auth gadget wiresRoot endpoint argument =
  case junctionProgramName endpoint of
    Just program -> Just (junctionButtonTuple runtimeExe auth gadget wiresRoot program argument)
    Nothing
      | isGizmoRuntimeEndpoint endpoint ->
          parseRunProgramInArgument argument >>= \(program, innerArg) ->
            Just (junctionButtonTuple runtimeExe auth gadget wiresRoot program innerArg)
    _ -> Nothing

junctionButtonTuple :: FilePath -> FilePath -> String -> FilePath -> String -> String -> String
junctionButtonTuple runtimeExe auth gadget wiresRoot program argument =
  show
    ( runtimeExe,
      unwords
        ( map quoteArg ["run-program-in", auth, gadget, program, wiresRoot]
            ++ [junctionArgument wiresRoot argument]
        )
    )

isGizmoRuntimeEndpoint :: FilePath -> Bool
isGizmoRuntimeEndpoint endpoint =
  map toLower (dropExtension (takeFileName endpoint)) == "gizmo-runtime"

parseRunProgramInArgument :: String -> Maybe (String, String)
parseRunProgramInArgument argument = do
  tokens <- parseQuotedWords argument
  guard (length tokens >= 6)
  guard (tokens !! 0 == "run-program-in")
  let program = tokens !! 3
      innerArg = unwords (drop 5 tokens)
  pure (program, innerArg)

parseQuotedWords :: String -> Maybe [String]
parseQuotedWords s = go (dropWhile isSpace s) []
  where
    go [] acc = Just (reverse acc)
    go ('"' : xs) acc =
      case break (== '"') xs of
        (token, '"' : rest) -> go (dropWhile isSpace rest) (token : acc)
        _ -> Nothing
    go (c : xs) acc
      | isSpace c = go xs acc
      | otherwise =
          let (token, rest) = break isSpace (c : xs)
           in go (dropWhile isSpace rest) (token : acc)

junctionProgramName :: FilePath -> Maybe String
junctionProgramName endpoint =
  let base = map toLower (dropExtension (takeFileName endpoint))
   in if base `elem` ["buttons", "wires", "garrage", "gofur", "codfish"]
        then Just base
        else Nothing

quoteArg :: String -> String
quoteArg value =
  "\"" ++ concatMap escape value ++ "\""
  where
    escape '"' = "\\\""
    escape c = [c]

junctionArgument :: FilePath -> String -> String
junctionArgument wiresRoot argument =
  case words argument of
    option : ".." : rest -> unwords (option : quoteArg wiresRoot : rest)
    _ -> argument

writeOnepushEndpoints :: FilePath -> String -> FilePath -> IO ()
writeOnepushEndpoints auth gadget root = do
  g <- load auth
  runtime <- resolveProgram g (GadgetName gadget) (ExeName "gizmo-runtime") >>= either fail pure
  runtimeExe <- makeAbsolute (resolvedPath runtime)
  authPath <- makeAbsolute auth
  RW.writeFileTextAs (root </> "onepush.bat") (renderOnepushBat runtimeExe authPath gadget)
  RW.writeFileTextAs (root </> "onepush.sh") (renderOnepushSh runtimeExe authPath gadget)

renderOnepushBat :: FilePath -> FilePath -> String -> String
renderOnepushBat runtimeExe auth gadget =
  unlines
    [ "@echo off",
      "setlocal EnableExtensions EnableDelayedExpansion",
      "set \"ROOT=%~dp0.\"",
      "set \"RUNTIME_EXE=" ++ runtimeExe ++ "\"",
      "set \"GADGETS_FILE=" ++ auth ++ "\"",
      "set \"GADGET_NAME=" ++ gadget ++ "\"",
      "",
      "set \"INSTALL_ONLY=0\"",
      "set \"BUTTONS_EXE=\"",
      "",
      ":parse_args",
      "if \"%~1\"==\"\" goto args_done",
      "if \"%~1\"==\"--install-only\" (",
      "    set \"INSTALL_ONLY=1\"",
      "    shift",
      "    goto parse_args",
      ")",
      "if \"%~1\"==\"--buttons\" (",
      "  if \"%~2\"==\"\" (",
      "    echo missing value for --buttons",
      "    exit /b 1",
      "  )",
      "  set \"BUTTONS_EXE=%~2\"",
      "  shift",
      "  shift",
      "  goto parse_args",
      ")",
      "echo unsupported option: %~1",
      "echo allowed options are --install-only and --buttons ^<path^>",
      "exit /b 1",
      "",
      ":args_done",
      "if \"%BUTTONS_EXE%\"==\"\" (",
      "  set \"RESOLVE_FILE=%TEMP%\\gizmo-buttons-%RANDOM%.txt\"",
      "  \"%RUNTIME_EXE%\" resolve-program-path \"%GADGETS_FILE%\" \"%GADGET_NAME%\" buttons > \"!RESOLVE_FILE!\"",
      "  if errorlevel 1 exit /b !ERRORLEVEL!",
      "  set /p BUTTONS_EXE=<\"!RESOLVE_FILE!\"",
      "  del \"!RESOLVE_FILE!\" >nul 2>nul",
      ")",
      "if not exist \"%BUTTONS_EXE%\" (",
      "  echo buttons executable not found: %BUTTONS_EXE%",
      "  exit /b 1",
      ")",
      "",
      "\"%BUTTONS_EXE%\" \"%ROOT%\\.build\\build.buttons\"",
      "if errorlevel 1 exit /b %ERRORLEVEL%",
      "",
      "\"%BUTTONS_EXE%\" \"%ROOT%\\.install\\install.buttons\"",
      "if errorlevel 1 exit /b %ERRORLEVEL%",
      "",
      "if \"%INSTALL_ONLY%\"==\"1\" exit /b 0",
      "",
      "\"%BUTTONS_EXE%\" \"%ROOT%\\.test\\test.buttons\"",
      "if errorlevel 1 exit /b %ERRORLEVEL%",
      "",
      "exit /b %ERRORLEVEL%"
    ]

renderOnepushSh :: FilePath -> FilePath -> String -> String
renderOnepushSh runtimeExe auth gadget =
  unlines
    [ "#!/usr/bin/env sh",
      "set -eu",
      "ROOT=$(CDPATH= cd -- \"$(dirname -- \"$0\")\" && pwd)",
      "RUNTIME_EXE=" ++ quoteSh runtimeExe,
      "GADGETS_FILE=" ++ quoteSh auth,
      "GADGET_NAME=" ++ quoteSh gadget,
      "INSTALL_ONLY=0",
      "BUTTONS_EXE=\"\"",
      "while [ \"$#\" -gt 0 ]; do",
      "  case \"$1\" in",
      "    --install-only) INSTALL_ONLY=1; shift ;;",
      "    --buttons) BUTTONS_EXE=\"$2\"; shift 2 ;;",
      "    *) echo \"unsupported option: $1\"; exit 1 ;;",
      "  esac",
      "done",
      "if [ -z \"$BUTTONS_EXE\" ]; then",
      "  BUTTONS_EXE=$(\"$RUNTIME_EXE\" resolve-program-path \"$GADGETS_FILE\" \"$GADGET_NAME\" buttons)",
      "fi",
      "\"$BUTTONS_EXE\" \"$ROOT/.build/build.buttons\"",
      "\"$BUTTONS_EXE\" \"$ROOT/.install/install.buttons\"",
      "if [ \"$INSTALL_ONLY\" = \"1\" ]; then exit 0; fi",
      "\"$BUTTONS_EXE\" \"$ROOT/.test/test.buttons\""
    ]

quoteSh :: String -> String
quoteSh value =
  "'" ++ concatMap escape value ++ "'"
  where
    escape '\'' = "'\\''"
    escape c = [c]

writeDefinitiveCabal :: FilePath -> String -> IO String
writeDefinitiveCabal file gadget = do
  plan <- loadPlan file gadget
  let out = gadgetCabalProject (planConsumer plan)
  rendered <- renderRewrittenEffectiveCabal out plan
  createDirectoryIfMissing True (takeDirectory out)
  RW.writeFileTextAs out rendered
  pure ("wrote " ++ out ++ "\n")

validateSimpleName :: String -> String -> IO ()
validateSimpleName label value =
  unless (not (null value) && all valid value) $
    fail ("invalid " ++ label ++ " name: " ++ value)
  where
    valid c = c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9'] || c `elem` ("._-" :: String)
