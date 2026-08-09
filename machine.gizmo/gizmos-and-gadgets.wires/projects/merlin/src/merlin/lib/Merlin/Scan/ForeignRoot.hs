-- | Tracked generated files must not name a collection root other than their own.
--
-- Lifecycle files are generated with absolute paths baked in: onepush scripts
-- set RUNTIME_EXE and GADGETS_FILE, junction planning stamps the source cabal
-- project, and button files name the tools they run. They are also tracked. So
-- whichever root last generated them is recorded in the repository, and if that
-- was a different collection the files keep pointing at it -- a tree that looks
-- complete and cannot build, because the paths resolve to somewhere that may
-- not exist on this machine at all.
--
-- Two ways in. Copying or forking a collection carries the old root's paths
-- across; that is how references to sibling collections survive here. Building
-- inside a scratchpad is worse, because the pad is a real path under this very
-- root: regeneration rewrites the tracked file to point into
-- .forks/scratchpads/..., and submitting that promotes a build configuration
-- aimed at a worktree that amalgamation is free to delete.
--
-- The scan is deliberately literal. It reads what the file actually says rather
-- than what a generator would emit today, because the whole failure is that the
-- artefact on disk disagrees with the tree it now lives in. Anything derived
-- from the generator would agree with itself and see nothing.
module Merlin.Scan.ForeignRoot where

import Data.Char
import Data.List
import Merlin.Scan.Gearbox
import Merlin.Types
import System.Directory
import System.FilePath

-- | Generated lifecycle artefacts, which are the files that carry roots.
--
-- Named by shape rather than by walking everything: source files have no
-- business holding an absolute collection path, so a hit in one of these is a
-- generation fault, while a hit elsewhere is a different problem with a
-- different fix.
foreignRootFileShapes :: [String]
foreignRootFileShapes =
  ["onepush.bat", "onepush.sh", "cabal.project", "clean.bat", ".buttons", ".config"]

isScannedShape :: FilePath -> Bool
isScannedShape path =
  let name = takeFileName path
   in any (`isSuffixOf` name) foreignRootFileShapes

-- | Directories that never hold a governed artefact.
--
-- .forks is skipped because a scratchpad is a checkout of the same tree: its
-- copies would be reported twice, and a pad legitimately holds pad paths while
-- it is open. What matters is that they never reach the governed tree.
foreignRootSkipDirs :: [String]
foreignRootSkipDirs = [".git", ".forks", "dist-newstyle", "node_modules", ".wrangler"]

collectScannedFiles :: FilePath -> IO [FilePath]
collectScannedFiles root = go root
  where
    go dir = do
      entries <- listDirectory dir
      fmap concat (mapM (visit dir) entries)
    visit dir entry = do
      let path = dir </> entry
      isDir <- doesDirectoryExist path
      if isDir
        then if entry `elem` foreignRootSkipDirs then pure [] else go path
        else pure [path | isScannedShape path]

-- | The collection a path names, if it names one.
--
-- A collection root is the directory holding the .gizmo directories, so the
-- segment after the gizmos container is the collection name. Comparing names
-- rather than full paths keeps the check independent of where the container
-- itself lives.
collectionNameIn :: String -> Maybe String
collectionNameIn text =
  case breakOnGizmos text of
    Nothing -> Nothing
    Just rest -> Just (takeWhile (\c -> c /= '\\' && c /= '/') rest)

breakOnGizmos :: String -> Maybe String
breakOnGizmos text =
  let lowered = map toLower text
      marker = "gizmos\\"
      markerAlt = "gizmos/"
   in case findAfter marker lowered text of
        Just rest -> Just rest
        Nothing -> findAfter markerAlt lowered text

findAfter :: String -> String -> String -> Maybe String
findAfter marker lowered original =
  case findIndex (isPrefixOf marker) (tails lowered) of
    Nothing -> Nothing
    Just i -> Just (drop (i + length marker) original)

-- | A line naming a collection that is not this one, or naming a scratchpad.
foreignRootLineIssues :: FilePath -> String -> FilePath -> Int -> String -> [Issue]
foreignRootLineIssues root collection file n line
  | scratchpadReference line =
      [Issue (makeRelative root file) n Error "foreign-root-scratchpad" (trimLine line)]
  | otherwise =
      [ Issue (makeRelative root file) n Error "foreign-root" (trimLine line)
      | Just named <- [collectionNameIn line],
        not (null named),
        map toLower named /= map toLower collection
      ]

scratchpadReference :: String -> Bool
scratchpadReference line =
  let lowered = map toLower line
   in "scratchpads\\" `isInfixOf` lowered || "scratchpads/" `isInfixOf` lowered

trimLine :: String -> String
trimLine = take 200 . dropWhile isSpace

scanForeignRootFile :: FilePath -> String -> FilePath -> IO [Issue]
scanForeignRootFile root collection file = do
  text <- readFile file
  length text `seq` pure ()
  pure (concat (zipWith (foreignRootLineIssues root collection file) [1 ..] (lines text)))

-- | The collection a tree belongs to, seen through a scratchpad if need be.
--
-- A scratchpad is a checkout of the collection at
-- <collection>/.forks/scratchpads/<gizmo>/<gadget>/<agent>, so its directory
-- name is the agent's. Taking that as the collection name would make every
-- correct reference to the governed root look foreign and bury the real faults
-- in hundreds of false ones. The pad's files are supposed to name the governed
-- collection, because that is what they will name once they land, so the
-- comparison has to be against the collection that governs the tree rather than
-- against the directory the tree happens to sit in.
governingCollectionName :: FilePath -> String
governingCollectionName root =
  let parts = splitDirectories (dropTrailingPathSeparator root)
      lowered = map (map toLower) parts
   in case findIndex (== ".forks") lowered of
        Just i | i > 0 -> parts !! (i - 1)
        _ -> takeFileName (dropTrailingPathSeparator root)

-- | Every foreign-root fault in a collection.
scanForeignRoots :: FilePath -> IO [Issue]
scanForeignRoots root = do
  let collection = governingCollectionName root
  files <- collectScannedFiles root
  fmap concat (mapM (scanForeignRootFile root collection) files)

-- | The components this decision actually rests on.
--
-- The generator writes the absolute paths, the artefact carries them, the scan
-- reads them back, and the cog route runs the scan. Mock any one of those and
-- the decision is unproven, so each is a gear and each must be load-bearing.
foreignRootGearCandidates :: FilePath -> [(String, FilePath)]
foreignRootGearCandidates root =
  [ ( "runtime-generator",
      root
        </> "machine.gizmo"
        </> "gizmos-and-gadgets.wires"
        </> "projects"
        </> "gizmo-runtime"
        </> "src"
        </> "gizmo-runtime"
        </> "lib"
        </> "GizmoRuntime.hs"
    ),
    ( "onepush-artefact",
      root </> "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "onepush.bat"
    ),
    ( "foreign-root-scan",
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
        </> "ForeignRoot.hs"
    ),
    ( "merlin-cog",
      root
        </> "machine.gizmo"
        </> "gizmos-and-gadgets.wires"
        </> "projects"
        </> "merlin"
        </> "src"
        </> "merlin"
        </> "lib"
        </> "Merlin"
        </> "Cog.hs"
    )
  ]

-- | Mutual tokens across each seam the decision crosses.
foreignRootGearLinks :: [GearLink]
foreignRootGearLinks =
  [ GearLink
      "generator-artefact"
      "runtime-generator"
      "onepush-artefact"
      ["RUNTIME_EXE", "GADGETS_FILE"],
    GearLink
      "scan-cog"
      "foreign-root-scan"
      "merlin-cog"
      ["scanForeignRoots"],
    GearLink
      "generator-scan"
      "runtime-generator"
      "foreign-root-scan"
      ["cabal.project"]
  ]

loadForeignRootGears :: FilePath -> IO [(String, String)]
loadForeignRootGears root = do
  loaded <- mapM load (foreignRootGearCandidates root)
  pure [(label, text) | (label, Just text) <- loaded]
  where
    load (label, path) = do
      present <- doesFileExist path
      if not present
        then pure (label, Nothing)
        else do
          text <- readFile path
          length text `seq` pure (label, Just text)
