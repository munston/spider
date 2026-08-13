module Spoons.Recovery where

import qualified Accelerator
import Control.Exception
import Control.Monad
import Data.List
import qualified OperationsHost
import qualified ReadWriteAndType as RW
import Spoons.Surface
import Spoons.RecoveryTransaction
import System.Directory
import System.Exit
import System.FilePath
import System.Process

data ToolChoice = Isolated | Installed | Missing
  deriving (Eq, Show)

data SporkRoute = Target | Fallback
  deriving (Eq, Show)

recoveryRoot :: FilePath -> FilePath
recoveryRoot root = root </> ".spoons" </> "bin"

snapshot :: FilePath -> IO String
snapshot root = do
  let destination = recoveryRoot root
  resolved <- forM recoveryTools $ \tool -> do
    source <- firstPresent (installedCandidates root tool)
    pure (tool, source)
  let missing = [toolName tool | (tool, Nothing) <- resolved]
  if not (null missing)
    then pure (unlines ("spoons snapshot: refused" : map (\name -> name ++ ": missing") missing))
    else do
      replaceDirectoryFromFiles destination [(source, toolRecovery tool) | (tool, Just source) <- resolved]
      pure (unlines ("spoons snapshot: ok" : [toolName tool ++ ": ok" | (tool, _) <- resolved]))

restore :: FilePath -> IO String
restore root = do
  let replacements =
        [ Replacement
            (recoveryRoot root </> toolRecovery tool)
            (root </> toolInstalled tool)
          | tool <- recoveryTools
        ]
  replaceFiles replacements
  pure (unlines ("spoons restore: ok" : [toolName tool ++ ": ok" | tool <- recoveryTools]))

runRecoveryTool :: FilePath -> String -> [String] -> IO String
runRecoveryTool root name args =
  case find ((== name) . toolName) recoveryTools of
    Nothing -> pure ("unknown recovery tool: " ++ name)
    Just tool -> do
      chosen <- chooseTool root tool
      maybe (pure ("recovery tool unavailable: " ++ name)) (runProcessTool args) chosen

runSporkTarget :: FilePath -> String -> [String] -> IO String
runSporkTarget root name args =
  case find ((== name) . sporkName) sporks of
    Nothing -> pure ("unknown spork: " ++ name)
    Just spork ->
      case find ((== sporkTargetTool spork) . toolName) recoveryTools of
        Nothing -> pure ("spork target unknown: " ++ sporkTargetTool spork)
        Just tool -> do
          target <- firstPresent (installedCandidates root tool)
          maybe (pure ("spork target unavailable: " ++ name)) (runProcessTool args) target

runSporkFallback :: FilePath -> String -> [String] -> IO String
runSporkFallback root name args =
  case find ((== name) . sporkName) sporks of
    Nothing -> pure ("unknown spork: " ++ name)
    Just spork -> withCurrentDirectory root (runLinked (sporkTargetTool spork) args)

runSpork :: SporkRoute -> FilePath -> String -> [String] -> IO String
runSpork Target = runSporkTarget
runSpork Fallback = runSporkFallback

runLinked :: String -> [String] -> IO String
runLinked "operations-hs" (option : args) = OperationsHost.go option args
runLinked "accelerator" (option : args) = Accelerator.go option args
runLinked name [] = pure ("spork fallback missing option: " ++ name)
runLinked name _ = pure ("spork fallback unavailable: " ++ name)

runProcessTool :: [String] -> FilePath -> IO String
runProcessTool args path = do
  (code, out, err) <- readProcessWithExitCode path args ""
  case code of
    ExitSuccess -> pure ("spoons tool: " ++ path ++ "\nexit: 0\n" ++ out ++ err)
    ExitFailure number -> fail ("spoons tool failed: " ++ path ++ " (exit " ++ show number ++ ")\n" ++ out ++ err)

chooseTool :: FilePath -> Tool -> IO (Maybe FilePath)
chooseTool root tool = do
  let isolated = recoveryRoot root </> toolRecovery tool
      installed = root </> toolInstalled tool
  isolatedPresent <- doesFileExist isolated
  installedPresent <- doesFileExist installed
  pure $
    case selectTool isolatedPresent installedPresent of
      Isolated -> Just isolated
      Installed -> Just installed
      Missing -> Nothing

selectTool :: Bool -> Bool -> ToolChoice
selectTool True _ = Isolated
selectTool False True = Installed
selectTool False False = Missing

fallbackSurvivesMissingTargets :: IO Bool
fallbackSurvivesMissingTargets =
  RW.withTempDirectory "spoons-spork-" $ \emptyRoot -> do
    landing <- runSporkFallback emptyRoot "landing" ["cog-drift-ignored"]
    planning <- runSporkFallback emptyRoot "planning" ["--list"]
    pure ("cog-drift-ignored: ok" `isInfixOf` landing && "advance" `isInfixOf` planning)

stageDistribution :: FilePath -> FilePath -> IO String
stageDistribution root destination = do
  resolved <- forM distributionNames $ \name -> do
    source <- distributionSource root name
    pure (name, source)
  let missing = [name | (name, Nothing) <- resolved]
  if not (null missing)
    then pure (unlines ("spoons distribution: refused" : map (\name -> name ++ ": missing") missing))
    else do
      replaceDirectoryFromFiles destination [(source, takeFileName source) | (_, Just source) <- resolved]
      pure (unlines ("spoons distribution: ok" : [name ++ ": ok" | (name, _) <- resolved]))

distributionSource :: FilePath -> String -> IO (Maybe FilePath)
distributionSource root name = firstPresent candidates
  where
    candidates =
      [ recoveryRoot root </> exe name,
        root </> "machine.gizmo" </> name ++ ".wires" </> "bin" </> exe name,
        root </> "llambda-site.gizmo" </> name ++ ".wires" </> "bin" </> exe name
      ]

firstPresent :: [FilePath] -> IO (Maybe FilePath)
firstPresent [] = pure Nothing
firstPresent (path : rest) = do
  present <- doesFileExist path
  if present then pure (Just path) else firstPresent rest

installedCandidates :: FilePath -> Tool -> [FilePath]
installedCandidates root tool =
  [root </> toolInstalled tool]

showCode :: ExitCode -> String
showCode ExitSuccess = "0"
showCode (ExitFailure code) = show code

tag :: Bool -> String
tag True = "ok"
tag False = "missing"

atomicRecoveryCog :: IO Bool
atomicRecoveryCog =
  RW.withTempDirectory "spoons-atomic-recovery-" $ \root -> do
    forM_ recoveryTools $ \tool -> do
      let installed = root </> toolInstalled tool
      createDirectoryIfMissing True (takeDirectory installed)
      RW.writeFileTextAs installed ("v1:" ++ toolName tool ++ "\n")
    firstSnapshot <- snapshot root
    let missingTool = last recoveryTools
    forM_ recoveryTools $ \tool -> RW.writeFileTextAs (root </> toolInstalled tool) ("v2:" ++ toolName tool ++ "\n")
    removeFile (root </> toolInstalled missingTool)
    refusedSnapshot <- snapshot root
    preserved <- RW.readFileStrict (recoveryRoot root </> toolRecovery (head recoveryTools))
    forM_ recoveryTools $ \tool -> RW.writeFileTextAs (root </> toolInstalled tool) ("live:" ++ toolName tool ++ "\n")
    removeFile (recoveryRoot root </> toolRecovery missingTool)
    refusedRestore <- try (restore root) :: IO (Either SomeException String)
    live <- mapM (RW.readFileStrict . (root </>) . toolInstalled) recoveryTools
    pure
      ( "spoons snapshot: ok" `isInfixOf` firstSnapshot
          && "spoons snapshot: refused" `isInfixOf` refusedSnapshot
          && preserved == "v1:" ++ toolName (head recoveryTools) ++ "\n"
          && either (const True) (const False) refusedRestore
          && live == ["live:" ++ toolName tool ++ "\n" | tool <- recoveryTools]
      )
