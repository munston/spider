{-| Short, worktree-isolated Cabal build roots for Garrage's bootstrap fallback. -}
module Garrage.ShortBuildPath (prepareCabalArgs) where

import Data.Bits
import Data.Char
import Data.List
import Data.Word
import Numeric
import System.Directory
import System.Environment
import System.FilePath

prepareCabalArgs :: FilePath -> [String] -> IO [String]
prepareCabalArgs workDir args =
  case suppliedBuildDir args of
    Just path -> createDirectoryIfMissing True path >> pure args
    Nothing -> do
      path <- shortBuildDirFor workDir
      createDirectoryIfMissing True path
      pure (args ++ ["--builddir=" ++ path])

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
      packageName = take 24 (safeLabel (takeFileName (dropTrailingPathSeparator absoluteWork)))
      packageIdentity = packageName ++ "-" ++ hashToken (normaliseCase (makeRelative worktree absoluteWork))
  pure (normalise (store </> collection </> worktreeToken </> packageIdentity))

findWorktreeRoot :: FilePath -> IO FilePath
findWorktreeRoot start = go (normalise start)
  where
    go dir = do
      markerFile <- doesFileExist (dir </> ".git")
      markerDir <- doesDirectoryExist (dir </> ".git")
      let parent = takeDirectory dir
      if markerFile || markerDir || parent == dir then pure dir else go parent

collectionIdentity :: FilePath -> (FilePath, FilePath)
collectionIdentity worktree =
  let collectionParent = takeDirectory worktree
      padsRoot = takeDirectory collectionParent
   in if takeFileName padsRoot == ".pads"
        then (takeDirectory padsRoot, safeLabel (takeFileName collectionParent))
        else (takeDirectory worktree, safeLabel (takeFileName worktree))

safeLabel :: String -> String
safeLabel raw =
  let cleaned = map replace raw
   in if null cleaned then "workspace" else cleaned
  where
    replace c | isAlphaNum c || c `elem` "-_." = c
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
