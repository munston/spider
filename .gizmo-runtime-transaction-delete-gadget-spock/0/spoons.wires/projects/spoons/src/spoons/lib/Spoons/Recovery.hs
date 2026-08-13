module Spoons.Recovery where

import qualified Accelerator
import Control.Monad
import Data.List
import qualified OperationsHost
import qualified ReadWriteAndType as RW
import Spoons.Surface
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
  createDirectoryIfMissing True destination
  copied <- forM recoveryTools $ \tool -> do
    source <- firstPresent (installedCandidates root tool)
    let target = destination </> toolRecovery tool
        present = maybe False (const True) source
    forM_ source (`copyFile` target)
    pure (toolName tool, present)
  pure (unlines (["spoons snapshot: " ++ tag (all snd copied)] ++ map render copied))
  where
    render (name, present) = name ++ ": " ++ tag present

restore :: FilePath -> IO String
restore root = do
  restored <- forM recoveryTools $ \tool -> do
    let source = recoveryRoot root </> toolRecovery tool
        target = root </> toolInstalled tool
    present <- doesFileExist source
    when present $ do
      createDirectoryIfMissing True (takeDirectory target)
      copyFile source target
    pure (toolName tool, present)
  pure (unlines (["spoons restore: " ++ tag (all snd restored)] ++ map render restored))
  where
    render (name, present) = name ++ ": " ++ tag present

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
  pure ("spoons tool: " ++ path ++ "\nexit: " ++ showCode code ++ "\n" ++ out ++ err)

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
  createDirectoryIfMissing True destination
  copied <- forM distributionNames $ \name -> do
    source <- distributionSource root name
    case source of
      Nothing -> pure (name, False)
      Just path -> copyFile path (destination </> takeFileName path) >> pure (name, True)
  pure (unlines (["spoons distribution: " ++ tag (all snd copied)] ++ map render copied))
  where
    render (name, present) = name ++ ": " ++ tag present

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
  (root </> toolInstalled tool) :
    [ root </> "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "projects" </> package </> "src" </> package </> "bin" </> exe "accelerator"
      | toolName tool == "accelerator",
        package <- ["operations-hs", "gizmo-runtime", "merlin"]
    ]

showCode :: ExitCode -> String
showCode ExitSuccess = "0"
showCode (ExitFailure code) = show code

tag :: Bool -> String
tag True = "ok"
tag False = "missing"
