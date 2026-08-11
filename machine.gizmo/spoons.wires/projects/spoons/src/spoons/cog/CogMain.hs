-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified ReadWriteAndType as RW
import qualified Spoons

main :: IO ()
main = do
  runCase "--list" [] (\s -> all (`isInfixOf` s) ["snapshot","restore","land","plan","distribute"])
  runCase "cog-spoons-gearbox" [] (\s -> all (`isInfixOf` s) ["spoons-gearbox: ok","gear-count: 6","mutation-detected: ok","surface-evidence: ok"])
  runCase "cog-spoons-surface" [] (\s -> s == "cog-spoons-surface: ok")
  runCase "cog-spoons-failure" [] (\s -> s == "cog-spoons-failure: ok")
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- Spoons.go option args
  if predicate value
    then return ()
    else do
      RW.putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure
