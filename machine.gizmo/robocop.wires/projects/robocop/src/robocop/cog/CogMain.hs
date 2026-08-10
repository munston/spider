-- generated-by: gofur codegen 0.1
module Main where

import System.Directory
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd

main :: IO ()
main = do
  root <- findProjectRoot
  project <- getCurrentDirectory
  runCase root project "--robocop" ([] ++ rootArgument "--robocop" root) (\s -> s == "hello robocop!")
  return ()

findProjectRoot :: IO FilePath
findProjectRoot = do
  current <- getCurrentDirectory
  return (normalise (current </> ".." </> ".." </> ".."))

runCase :: FilePath -> FilePath -> String -> [String] -> (String -> Bool) -> IO ()
runCase _root project option extraArgs predicate = do
  let exe = project </> "bin" </> "robocop.exe"
      args = option : extraArgs
  output <- Cmd.readProcess exe args ""
  let value = read output :: String
  if predicate value
    then return ()
    else do
      RW.putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure

rootArgument :: String -> FilePath -> [String]
rootArgument option root
  | option `elem` rootOptions = [root]
  | otherwise = []

rootOptions :: [String]
rootOptions = []
