module Main where

import Control.Exception
import Control.Monad
import LlambdaMicron
import System.Directory
import System.FilePath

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
  writeFile (micronRoot </> "bin" </> "llambda-micron.exe") "micron"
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
  ignoreFailure (removePathForcibly fixture)
  putStrLn "llambda-micron collection contract passed"

ignoreFailure :: IO () -> IO ()
ignoreFailure action = do
  result <- try action :: IO (Either SomeException ())
  case result of
    Left _ -> pure ()
    Right () -> pure ()
