module Robocop.FileEdit.Grep where

import Control.Monad
import Data.List
import Robocop.FileEdit.Path
import Robocop.ReadWriteAndType (fileTextBody, readFileText)
import System.Directory
import System.FilePath

-- | Search Haskell sources under a repo-relative root.
grepHsUnder :: FilePath -> String -> Maybe FilePath -> IO (Either String String)
grepHsUnder = grepUnder "grep-hs" (\name -> takeExtension name == ".hs")

-- | Search governed Haskell project descriptors (.nut/.cabal/.project) under
-- a repo-relative root. Same traversal and skip rules as 'grepHsUnder'; only
-- the accepted file set and the report label differ.
grepProjectUnder :: FilePath -> String -> Maybe FilePath -> IO (Either String String)
grepProjectUnder = grepUnder "grep-project" (\name -> takeExtension name `elem` projectExtensions)

grepUnder :: String -> (FilePath -> Bool) -> FilePath -> String -> Maybe FilePath -> IO (Either String String)
grepUnder label accept repoRoot pattern mRoot = do
  let searchRoot = maybe repoRoot id mRoot
  case resolveRepoPath repoRoot searchRoot of
    Left err -> pure (Left err)
    Right absRoot -> do
      hits <- collectHits accept absRoot repoRoot pattern
      pure (Right (renderGrepReport label pattern searchRoot hits))

collectHits :: (FilePath -> Bool) -> FilePath -> FilePath -> String -> IO [(FilePath, Int, String)]
collectHits accept root repoRoot pattern = go root
  where
    go dir = do
      entries <- listDirectory dir
      files <- filterM (\e -> doesFileExist (dir </> e)) entries
      dirs <- filterM (\e -> if skipDirectory e then pure False else doesDirectoryExist (dir </> e)) entries
      fileHits <- concat <$> mapM (scanFile dir) files
      nested <- concat <$> mapM (\entry -> go (dir </> entry)) dirs
      pure (fileHits ++ nested)
    scanFile dir entry
      | takeFileName entry == "." = pure []
      | not (accept entry) = pure []
      | otherwise = do
          let path = dir </> entry
          text <- fileTextBody <$> readFileText path
          pure
            [ (repoRel repoRoot path, n, line)
              | (n, line) <- zip [1 ..] (lines text),
                pattern `isInfixOf` line
            ]

skippedDirectories :: [String]
skippedDirectories = ["dist-newstyle", ".git", ".forks", ".gremlin-scratch", "node_modules", "tmp-patch-test"]

skipDirectory :: FilePath -> Bool
skipDirectory name =
  name `elem` skippedDirectories
    || "." `isPrefixOf` name
    || "tmp-" `isPrefixOf` name

repoRel :: FilePath -> FilePath -> FilePath
repoRel repoRoot absPath =
  let root = normalise repoRoot
      candidate = normalise absPath
      rootSegs = splitDirectories root
      pathSegs = splitDirectories candidate
   in foldl (</>) "." (drop (length rootSegs) pathSegs)

renderGrepReport :: String -> String -> FilePath -> [(FilePath, Int, String)] -> String
renderGrepReport label pattern root hits =
  unlines
    ( [ label ++ ":",
        "  pattern: " ++ pattern,
        "  root: " ++ root,
        "  hits: " ++ show (length hits)
      ]
        ++ map (\(path, lineNo, line) -> path ++ ":" ++ show lineNo ++ ":" ++ line) hits
    )
