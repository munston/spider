module Main where

import System.Environment
import qualified ReadWriteAndType as RW
import ReadWriteAndType.Version

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["bump-and-stamp", configPath, name, cabalPath] ->
      bumpAndStampCabal configPath name cabalPath >>= RW.putStrLn . renderVersionFull
    ["show", configPath, name] -> do
      entries <- readVersionConfig configPath
      case lookupVersion name entries of
        Nothing -> fail ("version is not configured: " ++ name)
        Just version -> RW.putStrLn (renderVersionFull version)
    _ -> fail "usage: rwat-version (bump-and-stamp CONFIG NAME CABAL | show CONFIG NAME)"
