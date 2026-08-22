-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified ReadWriteAndType as RW
import qualified Spock

main :: IO ()
main = do
  runCase "--list" [] (\s -> all (`isInfixOf` s) ["forge","verbatim","verbatim-gizmo","standalone","remodularize","cog-spock-forge","cog-spock-remodularize"])
  runCase "cog-spock-forge" [] (\s -> s == "cog-spock-forge: ok")
  runCase "cog-spock-standalone" [] (\s -> s == "cog-spock-standalone: ok")
  runCase "cog-spock-reject-drift" [] (\s -> s == "cog-spock-reject-drift: ok")
  runCase "cog-spock-remodularize" [] (\s -> s == "cog-spock-remodularize: ok")
  runCase "cog-spock-reject-remodularize" [] (\s -> s == "cog-spock-reject-remodularize: ok")
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- Spock.go option args
  if predicate value
    then return ()
    else do
      RW.putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure