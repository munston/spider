module Robocop.FileEdit.Path where

import System.FilePath

guardHsRepoPath :: FilePath -> FilePath -> Either String FilePath
guardHsRepoPath repoRoot rel =
  case resolveRepoPath repoRoot rel of
    Left err -> Left err
    Right absPath ->
      let (_, ext) = splitExtension absPath
       in if ext /= ".hs"
            then Left ("file-edit: only .hs paths are allowed: " ++ rel)
            else Right absPath

guardProjectRepoPath :: FilePath -> FilePath -> Either String FilePath
guardProjectRepoPath repoRoot rel =
  case resolveRepoPath repoRoot rel of
    Left err -> Left err
    Right absPath ->
      if takeExtension absPath `elem` projectExtensions
        then Right absPath
        else Left ("file-edit: only Haskell project descriptors are allowed: " ++ rel)

guardRepairRepoPath :: FilePath -> FilePath -> Either String FilePath
guardRepairRepoPath repoRoot rel
  | takeExtension rel == ".hs" = guardHsRepoPath repoRoot rel
  | otherwise = guardProjectRepoPath repoRoot rel

projectExtensions :: [String]
projectExtensions = [".nut", ".cabal", ".project"]

resolveRepoPath :: FilePath -> FilePath -> Either String FilePath
resolveRepoPath repoRoot rel =
  let root = normalise repoRoot
      candidate =
        normalise
          ( if isAbsolute rel
              then rel
              else root </> rel
          )
      rootSegs = splitDirectories root
      pathSegs = splitDirectories candidate
   in if take (length rootSegs) pathSegs == rootSegs
        then Right candidate
        else Left ("file-edit: path escapes repo root: " ++ rel)
