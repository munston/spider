-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified Cloudflare
import qualified ReadWriteAndType as RW

main :: IO ()
main = do
  runCase "--list" [] (\s -> "--list" `isInfixOf` s)
  runCase "--generate-site" [] (\s -> "generated static site in public" `isInfixOf` s)
  runCase "--self-test" [] (\s -> "cloudflare self-test pass" `isInfixOf` s)
  runCase "--deploy-cog" [] (\s -> "cloudflare deploy cog pass" `isInfixOf` s)
  runCase "cog-site-behavior" [] (\s -> "llambda-site-behavior-cog:ok" `isInfixOf` s && "gear-count:11" `isInfixOf` s)
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- Cloudflare.go option args
  if predicate value
    then return ()
    else do
      RW.putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure
