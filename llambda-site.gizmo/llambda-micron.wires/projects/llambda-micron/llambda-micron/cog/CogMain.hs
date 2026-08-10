-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified LlambdaMicron
import qualified ReadWriteAndType as RW

main :: IO ()
main = do
  runCase "cog-micron-command-surface" [] (\s -> s == "cog-micron-command-surface: ok")
  runCase "cog-micron-collection-layouts" [] (\s -> s == "cog-micron-collection-layouts: ok")
  runCase "cog-micron-build-classification" [] (\s -> s == "cog-micron-build-classification: ok")
  runCase "cog-micron-build-dispatch" [] (\s -> s == "cog-micron-build-dispatch: ok")
  runCase "cog-micron-gearbox" [] (\s -> "cog-micron-gearbox: ok" `isInfixOf` s && "gear-count: 7" `isInfixOf` s && "coherence: 0" `isInfixOf` s && "mock-detected: ok" `isInfixOf` s && "MICRON-TARGETED-BUILD" `isInfixOf` s)
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- LlambdaMicron.go option args
  if predicate value
    then return ()
    else do
      RW.putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure
