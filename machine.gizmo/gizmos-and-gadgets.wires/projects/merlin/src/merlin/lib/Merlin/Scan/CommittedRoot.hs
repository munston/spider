-- | The same rule applied to what is committed rather than what is on disk.
--
-- Lifecycle artefacts are regenerated per machine, so the copy in a working
-- tree legitimately names whatever root last built it. That makes the working
-- tree a weak place to enforce anything: a local build is not a fault, and a
-- check that failed on one would cry wolf on every developer who ever compiled.
--
-- What is committed is a different matter. Those bytes travel. A contaminated
-- artefact in a commit reaches every clone and every landing, and because
-- ignoredDrift excludes these paths, worktree-sync will never correct one --
-- so a bad commit here is not self-healing, it is permanent until somebody
-- notices. That asymmetry is the whole reason this module exists separately:
-- the working tree is allowed to vary, the commit is not.
--
-- Read through git rather than off disk, deliberately. Reading the file would
-- just re-check what the other scan already covers and would say nothing about
-- the thing that actually propagates.
module Merlin.Scan.CommittedRoot where

import Data.List
import Merlin.Scan.ForeignRoot
import Merlin.Scan.Gearbox
import Merlin.Types
import System.Directory
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd

-- | Tracked files of a shape that carries roots.
--
-- Tracked is the point: an untracked artefact is machine-local state and no
-- concern of ours, while a tracked one is a promise to everybody who clones.
trackedScannedFiles :: FilePath -> IO [FilePath]
trackedScannedFiles root = do
  (code, out, _) <- Cmd.readProcessWithExitCode "git" ["-C", root, "ls-files", "-z"] ""
  if code /= ExitSuccess
    then pure []
    else pure [path | path <- splitNul out, isScannedShape path]

splitNul :: String -> [String]
splitNul text = case break (== '\0') text of
  (chunk, []) -> [chunk | not (null chunk)]
  (chunk, _ : rest) -> [chunk | not (null chunk)] ++ splitNul rest

committedFileText :: FilePath -> FilePath -> IO (Maybe String)
committedFileText root path = do
  (code, out, _) <- Cmd.readProcessWithExitCode "git" ["-C", root, "show", "HEAD:" ++ path] ""
  pure (if code == ExitSuccess then Just out else Nothing)

-- | Mark an issue as being about the commit, not the working copy.
--
-- Same fault, different severity of consequence, and whoever reads the report
-- needs to know which one they are looking at: a working-tree hit is fixed by
-- rebuilding, a committed hit has to be repaired and landed.
asCommitted :: Issue -> Issue
asCommitted (Issue file n severity rule text) =
  Issue file n severity ("committed-" ++ rule) text

-- | Every foreign-root fault in what the repository actually carries.
scanForeignRootsCommitted :: FilePath -> IO [Issue]
scanForeignRootsCommitted root = do
  let collection = governingCollectionName root
  files <- trackedScannedFiles root
  fmap (map asCommitted . concat) (mapM (scanOne collection) files)
  where
    scanOne collection path = do
      text <- committedFileText root path
      case text of
        Nothing -> pure []
        Just content ->
          pure
            ( concat
                ( zipWith
                    (foreignRootLineIssues root collection (root </> path))
                    [1 ..]
                    (lines content)
                )
            )

-- | This scan is its own component, so it carries its own gear.
--
-- Without one the cog could call a stub and still report a clean commit, which
-- is the precise failure the gearbox exists to make impossible.
committedGearCandidates :: FilePath -> [(String, FilePath)]
committedGearCandidates root =
  [ ( "committed-root-scan",
      root
        </> "machine.gizmo"
        </> "gizmos-and-gadgets.wires"
        </> "projects"
        </> "merlin"
        </> "src"
        </> "merlin"
        </> "lib"
        </> "Merlin"
        </> "Scan"
        </> "CommittedRoot.hs"
    )
  ]

committedGearLinks :: [GearLink]
committedGearLinks =
  [ GearLink
      "committed-scan-cog"
      "committed-root-scan"
      "merlin-cog"
      ["scanForeignRootsCommitted"]
  ]

-- | Gears are read from disk, not from git.
--
-- A gear stands for the component as it exists now. Reading it out of HEAD
-- would report the scan as missing for as long as it was uncommitted, which is
-- exactly while somebody is working on it and most wants the probe to run.
loadCommittedGears :: FilePath -> IO [(String, String)]
loadCommittedGears root = do
  loaded <- mapM load (committedGearCandidates root)
  pure [(label, text) | (label, Just text) <- loaded]
  where
    load (label, path) = do
      present <- doesFileExist path
      if not present
        then pure (label, Nothing)
        else do
          text <- RW.readFileStrict path
          length text `seq` pure (label, Just text)
