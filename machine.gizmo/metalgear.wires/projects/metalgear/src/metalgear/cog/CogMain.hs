-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified ReadWriteAndType as RW
import qualified Metalgear

main :: IO ()
main = do
  runCase "--list" [] (\s -> all (`isInfixOf` s) ["plan","check","cog-metalgear-plan","cog-metalgear-gearbox"])
  runCase "cog-metalgear-plan" [] (\s -> "cog-metalgear-plan: ok" `isInfixOf` s && "capabilities: 5" `isInfixOf` s)
  runCase "cog-metalgear-gearbox" [] (\s -> all (`isInfixOf` s) ["metalgear-gearbox: ok","gear-count: 4","capability-count: 5","mutation-detected: ok"])
  runCase "cog-metalgear-operability" [] (\s -> s == "cog-metalgear-operability: ok")
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- Metalgear.go option args
  if predicate value
    then return ()
    else do
      RW.putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure
