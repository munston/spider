-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Directory
import System.Exit
import System.FilePath
import System.Process

main :: IO ()
main = do
  root <- findProjectRoot
  project <- getCurrentDirectory
  runCase root project "--list" ([] ++ rootArgument "--list" root) (\s -> "--list" `isInfixOf` s)
  runCase root project "--generate-site" ([] ++ rootArgument "--generate-site" root) (\s -> "generated static site in public" `isInfixOf` s)
  runCase root project "--self-test" ([] ++ rootArgument "--self-test" root) (\s -> "cloudflare self-test pass" `isInfixOf` s)
  runCase root project "--deploy-cog" ([] ++ rootArgument "--deploy-cog" root) (\s -> "cloudflare deploy cog pass" `isInfixOf` s)
  return ()

findProjectRoot :: IO FilePath
findProjectRoot = do
  current <- getCurrentDirectory
  return (normalise (current </> ".." </> ".." </> ".."))

runCase :: FilePath -> FilePath -> String -> [String] -> (String -> Bool) -> IO ()
runCase _root project option extraArgs predicate = do
  let exe = project </> "bin" </> "cloudflare.exe"
      args = option : extraArgs
  output <- readProcess exe args ""
  let value = read output :: String
  if predicate value
    then return ()
    else do
      putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure

rootArgument :: String -> FilePath -> [String]
rootArgument option root
  | option `elem` rootOptions = [root]
  | otherwise = []

rootOptions :: [String]
rootOptions = []
