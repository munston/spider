-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified ReadWriteAndType as RW
import qualified Accelerator

main :: IO ()
main = do
  runCase "--list" [] (\s -> "--list" `isInfixOf` s && "init" `isInfixOf` s && "advance" `isInfixOf` s)
  runCase "source-check" [] (\s -> "source-check: ok" `isInfixOf` s && "haskell-accelerator: present" `isInfixOf` s && "runtime: haskell" `isInfixOf` s && "lsc1.json: present" `isInfixOf` s)
  runCase "sample" [] (\s -> "LS_FORK_ACCELERATOR_V1" `isInfixOf` s && "lsc1" `isInfixOf` s && "agents" `isInfixOf` s)
  runCase "sample-status" [] (\s -> "lambdascript/core accelerator lsc1" `isInfixOf` s && "current=1" `isInfixOf` s && "ed:" `isInfixOf` s && "edd:" `isInfixOf` s && "eddy:" `isInfixOf` s)
  runCase "queue-plan-check" [] (\s -> s == "queue-plan-check: ok")
  runCase "cog-replay-gearbox" [] (\s -> "accelerator-replay-gearbox: ok" `isInfixOf` s && "gear-count: 7" `isInfixOf` s && "coherence: 0" `isInfixOf` s && "mock-detected: ok" `isInfixOf` s)
  runCase "cog-option-refusal" [] (\s -> s == "cog-option-refusal: ok")
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- Accelerator.go option args
  if predicate value
    then return ()
    else do
      RW.putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure
