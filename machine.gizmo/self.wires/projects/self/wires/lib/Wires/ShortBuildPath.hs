{-|
Module: Wires.ShortBuildPath

Keep Cabal's mutable build tree outside deeply nested source and scratchpad
paths. The location is deterministic per collection, worktree and Cabal
working directory, so concurrent scratchpads never share build state.
-}
module Wires.ShortBuildPath
  ( prepareCabalArgs,
    shortBuildDirFor,
    suppliedBuildDir
  ) where

import Data.Bits
import Data.Char
import Data.List
import Data.Word
import Numeric
import System.Directory
import System.Environment
import System.FilePath

prepareCabalArgs :: FilePath -> [String] -> IO (FilePath, [String])
prepareCabalArgs workDir args = do
  defaultDir <- shortBuildDirFor workDir
  let buildDir = maybe defaultDir normalise (suppliedBuildDir args)
      prepared = case suppliedBuildDir args of
        Just _ -> args
        Nothing -> args ++ ["--builddir=" ++ buildDir]
  createDirectoryIfMissing True buildDir
  pure (buildDir, prepared)

suppliedBuildDir :: [String] -> Maybe FilePath
suppliedBuildDir [] = Nothing
suppliedBuildDir ("--builddir" : path : _) = Just path
suppliedBuildDir (arg : rest) =
  case stripPrefix "--builddir=" arg of
    Just path | not (null path) -> Just path
    _ -> suppliedBuildDir rest

shortBuildDirFor :: FilePath -> IO FilePath
shortBuildDirFor workDir = do
  absoluteWork <- makeAbsolute workDir
  worktree <- findWorktreeRoot absoluteWork
  override <- lookupEnv "WIRES_BUILD_ROOT"
  let (anchor, collection) = collectionIdentity worktree
      store = maybe (anchor </> ".builds") normalise override
      worktreeToken = hashToken (normaliseCase worktree)
      relativeWork = makeRelative worktree absoluteWork
      packageName = shortLabel (takeFileName (dropTrailingPathSeparator absoluteWork))
      packageIdentity = packageName ++ "-" ++ hashToken (normaliseCase relativeWork)
  pure (normalise (store </> collection </> worktreeToken </> packageIdentity))

findWorktreeRoot :: FilePath -> IO FilePath
findWorktreeRoot start = go (normalise start)
  where
    go dir = do
      markerFile <- doesFileExist (dir </> ".git")
      markerDir <- doesDirectoryExist (dir </> ".git")
      let parent = takeDirectory dir
      if markerFile || markerDir || parent == dir
        then pure dir
        else go parent

collectionIdentity :: FilePath -> (FilePath, FilePath)
collectionIdentity worktree =
  let collectionParent = takeDirectory worktree
      padsRoot = takeDirectory collectionParent
   in if takeFileName padsRoot == ".pads"
        then (takeDirectory padsRoot, safeLabel (takeFileName collectionParent))
        else (takeDirectory worktree, safeLabel (takeFileName worktree))

shortLabel :: String -> String
shortLabel raw = take 24 (safeLabel raw)

safeLabel :: String -> String
safeLabel raw =
  let cleaned = map replace raw
   in if null cleaned then "workspace" else cleaned
  where
    replace c
      | isAlphaNum c || c `elem` "-_." = c
      | otherwise = '-'

normaliseCase :: FilePath -> FilePath
normaliseCase = map toLower . normalise

hashToken :: String -> String
hashToken value =
  let rendered = showHex (foldl' fnvStep fnvOffset value) ""
   in replicate (8 - length rendered) '0' ++ rendered

fnvOffset :: Word32
fnvOffset = 2166136261

fnvStep :: Word32 -> Char -> Word32
fnvStep hashValue character = (hashValue `xor` fromIntegral (ord character)) * 16777619
