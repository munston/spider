-- generated-by: gofur codegen 0.1
module Main where

import Data.List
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
  runCase root project "--list" ([] ++ rootArgument "--list" root) (\s -> "--list" `isInfixOf` s)
  runCase root project "--self-test" ([] ++ rootArgument "--self-test" root) (\s -> "aws-host self-test pass" `isInfixOf` s)
  runCase root project "--describe" ([] ++ rootArgument "--describe" root) (\s -> "AWS host controller" `isInfixOf` s)
  runCase root project "--config-keys" ([] ++ rootArgument "--config-keys" root) (\s -> "AWS_HOST_CONFIG" `isInfixOf` s)
  return ()

findProjectRoot :: IO FilePath
findProjectRoot = do
  current <- getCurrentDirectory
  return (normalise (current </> ".." </> ".." </> ".."))

runCase :: FilePath -> FilePath -> String -> [String] -> (String -> Bool) -> IO ()
runCase _root project option extraArgs predicate = do
  let exe = project </> "bin" </> "aws-host.exe"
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
