module OperationsHost.Git where

import Control.Monad
import System.Directory
import System.FilePath
import OperationsHost.Base

-- | The bare governed repository that sits beside a collection.
governedOrigin :: FilePath -> FilePath
governedOrigin active = dropTrailingPathSeparator active ++ "-origin.git"

-- | Bring a dedicated clone of the governed origin up to date, making it if absent.
prepareGovernedClone :: FilePath -> FilePath -> IO ()
prepareGovernedClone origin work = do
  hasGit <- doesDirectoryExist (work </> ".git")
  if hasGit
    then do
      git_ work ["remote", "set-url", "origin", origin]
      git_ work ["fetch", "-q", "--prune", "origin"]
    else do
      present <- doesDirectoryExist work
      when present (safeRemoveDir work)
      createDirectoryIfMissing True (takeDirectory work)
      -- No file contents up front. This repository carries compiled binaries in
      -- its history -- some three hundred megabytes of them -- and a landing
      -- reads source, not every artefact ever built here. Git fetches the blobs
      -- it actually touches, on demand.
      git_ (takeDirectory work) ["clone", "-q", "--filter=blob:none", origin, work]
  inside <- gitMaybe work ["rev-parse", "--is-inside-work-tree"]
  unless (inside == Just "true") $
    fail ("governed worktree is invalid: " ++ work)

-- | Both operations refuse to start without a patch and a governed origin.
requireGovernedInputs :: FilePath -> FilePath -> IO ()
requireGovernedInputs patch origin = do
  hasPatch <- doesFileExist patch
  unless hasPatch $ fail ("patch file not found: " ++ patch)
  hasOrigin <- doesFileExist (origin </> "HEAD")
  unless hasOrigin $ fail ("governed origin repository not found: " ++ origin)

-- | Copy the governed gizmo directory over the live one.
--
-- This is the step both landing and crashing finish with, and the reason both
-- refuse to start while the tree holds unlanded work: anything here that the
-- patch did not carry is overwritten without record. Build outputs are skipped
-- because they are reproducible and copying them is what made this slow.
refreshGizmoDirectory :: FilePath -> FilePath -> IO ()
refreshGizmoDirectory source destination = do
  present <- doesDirectoryExist source
  unless present $ fail ("governed gizmo directory missing: " ++ source)
  createDirectoryIfMissing True destination
  mergeDirectory source destination

mergeDirectory :: FilePath -> FilePath -> IO ()
mergeDirectory source destination = do
  createDirectoryIfMissing True destination
  entries <- listDirectory source
  forM_ entries $ \entry -> do
    let from = source </> entry
        to = destination </> entry
    isDir <- doesDirectoryExist from
    if isDir
      then unless (entry `elem` refreshExcludedDirs) (mergeDirectory from to)
      else copyFile from to

refreshExcludedDirs :: [String]
refreshExcludedDirs = ["bin", "dist-newstyle"]