-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified ReadWriteAndType as RW
import qualified OperationsHost

main :: IO ()
main = do
  runCase "cog-drift-ignored" [] (\s -> s == "cog-drift-ignored: ok")
  runCase "cog-drift-row" [] (\s -> s == "cog-drift-row: ok")
  runCase "cog-slash-key" [] (\s -> s == "cog-slash-key: ok")
  runCase "cog-guard-patch-coverage" [] (\s -> s == "cog-guard-patch-coverage: ok")
  runCase "cog-governance-reachability" [] (\s -> s == "cog-governance-reachability: ok")
  runCase "cog-governance-deletion" [] (\s -> s == "cog-governance-deletion: ok")
  runCase "cog-governance-workflows" [] (\s -> s == "cog-governance-workflows: ok")
  runCase "cog-scratchpad-exclusive" [] (\s -> s == "cog-scratchpad-exclusive: ok")
  runCase "cog-governance-gearbox" [] (\s -> "cog-governance-gearbox: ok" `isInfixOf` s && "gear-count: 9" `isInfixOf` s && "coherence: 0" `isInfixOf` s && "mock-detected: ok" `isInfixOf` s && "GOV-REACHABLE-REFS" `isInfixOf` s && "GOV-REPLAY-QUEUE-CALLSIGN" `isInfixOf` s && "GOV-ACCELERATOR-REPLAY-GEARBOX" `isInfixOf` s)
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- OperationsHost.go option args
  if predicate value
    then return ()
    else do
      RW.putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure
