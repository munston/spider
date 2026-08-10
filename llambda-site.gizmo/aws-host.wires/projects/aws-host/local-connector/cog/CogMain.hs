-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified LlambdaConnector
import qualified ReadWriteAndType as RW

main :: IO ()
main = do
  runCase "cog-connector-gearbox" [] (\s -> "connector-cog: ok" `isInfixOf` s && "connector-gearbox-coherent: ok" `isInfixOf` s && "connector-mock-detected: ok" `isInfixOf` s)
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- LlambdaConnector.go option args
  if predicate value
    then return ()
    else do
      RW.putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure
