module Main where

import Control.Exception
import Control.Monad
import Data.List
import LlambdaMicron
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

main :: IO ()
main = do
  temporary <- getTemporaryDirectory
  let fixture = temporary </> "llambda-micron-collection-contract"
      machineRoot = fixture </> "machine-layout.gizmos"
      micronRoot = fixture </> "micron-layout.gizmos"
      invalidRoot = fixture </> "invalid-layout.gizmos"
  ignoreFailure (removePathForcibly fixture)
  createDirectoryIfMissing True (machineRoot </> "machine.gizmo")
  createDirectoryIfMissing True (micronRoot </> "bin")
  createDirectoryIfMissing True invalidRoot
  RW.writeFileTextAs (micronRoot </> "bin" </> "llambda-micron.exe") "micron"
  expectedMachine <- canonicalizePath machineRoot
  expectedMicron <- canonicalizePath micronRoot
  actualMachine <- resolveCollection (Just machineRoot)
  actualMicron <- resolveCollection (Just micronRoot)
  unless (actualMachine == expectedMachine) (fail "machine collection was not resolved")
  unless (actualMicron == expectedMicron) (fail "micron-only collection was not resolved")
  invalid <- try (resolveCollection (Just invalidRoot)) :: IO (Either SomeException FilePath)
  case invalid of
    Left _ -> pure ()
    Right value -> fail ("invalid collection was accepted: " ++ value)
  unless (micronCommands == ["ship", "land", "crash", "receive", "safety-advance"]) (fail "micron command surface changed unexpectedly")
  let (selected, retained) = takeCollectionRoot ["land", "--collection-root", machineRoot, "gizmo", "gadget", "agent", "patch.json"]
  unless (selected == Just machineRoot && "patch.json" `elem` retained) (fail "trusted collection root parsing changed")
  success <- runTargetedBuild (pure "compiler report")
  unless ("landed and built" `isInfixOf` success) (fail "successful targeted build lacked its marker")
  failed <- try (runTargetedBuild (fail "predictable compiler failure")) :: IO (Either SomeException String)
  case failed of
    Left _ -> pure ()
    Right output -> fail ("failed targeted build returned a success marker: " ++ output)
  ignoreFailure (removePathForcibly fixture)
  RW.putStrLn "llambda-micron collection contract passed"

ignoreFailure :: IO () -> IO ()
ignoreFailure action = do
  result <- try action :: IO (Either SomeException ())
  case result of
    Left _ -> pure ()
    Right () -> pure ()
