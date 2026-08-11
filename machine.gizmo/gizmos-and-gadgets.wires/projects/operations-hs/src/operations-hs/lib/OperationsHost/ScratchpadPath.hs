-- | Short physical paths for persistent scratchpad worktrees.
--
-- Scratchpad identity still consists of collection, gizmo, gadget, and agent,
-- but identity does not need to be represented as four nested directories.
-- Keeping worktrees beside the collection also prevents every package and
-- compiler path from inheriting @.forks/scratchpads/...@.
module OperationsHost.ScratchpadPath where

import System.FilePath

scratchpadStore :: FilePath -> FilePath
scratchpadStore root =
  takeDirectory collection </> ".pads" </> takeFileName collection
  where
    collection = dropTrailingPathSeparator root

scratchpadPath :: FilePath -> String -> String -> String -> FilePath
scratchpadPath root gizmo gadget agent =
  scratchpadStore root </> flatScratchpadName gizmo gadget agent

flatScratchpadName :: String -> String -> String -> FilePath
flatScratchpadName gizmo gadget agent = gizmo ++ "+" ++ gadget ++ "+" ++ agent

-- | Location used before the flat sibling store was introduced.
legacyScratchpadPath :: FilePath -> String -> String -> String -> FilePath
legacyScratchpadPath root gizmo gadget agent =
  root </> ".forks" </> "scratchpads" </> gizmo </> gadget </> agent

scratchpadCandidates :: FilePath -> String -> String -> String -> [FilePath]
scratchpadCandidates root gizmo gadget agent =
  [scratchpadPath root gizmo gadget agent, legacyScratchpadPath root gizmo gadget agent]

scratchpadSearchRoots :: FilePath -> [FilePath]
scratchpadSearchRoots root =
  [scratchpadStore root, root </> ".forks" </> "scratchpads"]
