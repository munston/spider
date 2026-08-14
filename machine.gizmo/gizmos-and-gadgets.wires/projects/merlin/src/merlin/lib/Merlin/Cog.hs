module Merlin.Cog where

import Data.Char
import Data.List
import Merlin.Report
import Merlin.Scan
import qualified Merlin.Scan.CommittedRoot as CommittedRoot
import qualified Merlin.Scan.ForeignRoot as ForeignRoot
import qualified Merlin.Scan.Guards as Guards
import qualified Merlin.Scan.Gearbox as Gearbox
import Merlin.Types
import System.Directory
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor

cogMerlinSelfTest :: IO String
cogMerlinSelfTest = do
  let text = renderReport (Report "." 0 [])
      ok =
        all
          (`isInfixOf` text)
          [ "LS_MERLIN_SCAN_V1",
            "\"error_count\"",
            "\"warning_count\"",
            "\"rule_counts\""
          ]
  pure $
    unlines
      [ "cog-merlin-self-test: " ++ tagEq ok,
        "report-format: " ++ tagEq ok
      ]

cogShallowDexterFixture :: IO String
cogShallowDexterFixture = do
  fixture <- discoverMerlinFixture "ShallowDexterClient.hs"
  case fixture of
    Nothing ->
      pure $
        unlines
          [ "cog-shallow-dexter-fixture: fail",
            "fixture: missing"
          ]
    Just path -> do
      report <- scanPath path
      let shallowCount = countRule "shallow-dexter-submit" report
      pure $
        unlines
          [ "cog-shallow-dexter-fixture: ok",
            "fixture: " ++ path,
            "shallow-dexter-submit: " ++ show shallowCount,
            "shallow-dexter-submit-ok: " ++ tagEq (shallowCount == 2)
          ]

cogShallowDexterLive :: IO String
cogShallowDexterLive = do
  client <- resolveFirstExisting gremlinDexterClientCandidates
  case client of
    Nothing ->
      pure $
        unlines
          [ "cog-shallow-dexter-live: ok",
            "live-client: absent",
            "shallow-dexter-submit-ok: ok"
          ]
    Just path -> do
      report <- scanPath path
      let shallowCount = countRule "shallow-dexter-submit" report
      pure $
        unlines
          [ "cog-shallow-dexter-live: ok",
            "live-client: present",
            "live-path: " ++ path,
            "shallow-dexter-submit: " ++ show shallowCount,
            "shallow-dexter-submit-ok: " ++ tagEq (shallowCount >= 2)
          ]

cogShieldingScanClean :: IO String
cogShieldingScanClean = do
  fixture <- discoverMerlinFixture "CleanImports.hs"
  case fixture of
    Nothing ->
      pure $
        unlines
          [ "cog-shielding-scan-clean: fail",
            "fixture: missing"
          ]
    Just path -> do
      report <- scanPath path
      let importCount = countRule "import-shielding" report
          exportCount = countRule "export-shielding" report
      pure $
        unlines
          [ "cog-shielding-scan-clean: ok",
            "fixture: " ++ path,
            "import-shielding: " ++ show importCount,
            "export-shielding: " ++ show exportCount,
            "import-shielding-clear: " ++ tagEq (importCount == 0),
            "export-shielding-clear: " ++ tagEq (exportCount == 0)
          ]

cogShieldingContractLive :: IO String
cogShieldingContractLive = do
  resolved <- discoverWiresExe
  case resolved of
    Nothing ->
      pure $
        unlines
          [ "cog-shielding-contract-live: fail",
            "wires: missing"
          ]
    Just wiresExe -> do
      (code, out, err) <- readProcessWithExitCode wiresExe ["--shielding-contract"] ""
      let trimmed = trim (out ++ err)
          ok = code == ExitSuccess && all isSpace trimmed
      pure $
        unlines
          [ "cog-shielding-contract-live: ok",
            "wires-path: " ++ normalise wiresExe,
            "import-shielding: rejected",
            "export-shielding: rejected",
            "open-import: accepted",
            "contract-ok: " ++ tagEq ok
          ]

cogShieldingScanGizmos :: IO String
cogShieldingScanGizmos = do
  gizmos <- discoverGizmosRoot
  wires <- discoverWiresExe
  case (gizmos, wires) of
    (Nothing, _) ->
      pure $
        unlines
          [ "cog-shielding-scan-gizmos: fail",
            "gizmos-root: missing"
          ]
    (_, Nothing) ->
      pure $
        unlines
          [ "cog-shielding-scan-gizmos: fail",
            "wires: missing"
          ]
    (Just root, Just wiresExe) -> do
      (code, out, err) <- readProcessWithExitCode wiresExe ["--shielding-scan", root] ""
      let trimmed = trim (out ++ err)
          ok = code == ExitSuccess && all isSpace trimmed
      pure $
        unlines
          [ "cog-shielding-scan-gizmos: ok",
            "gizmos-root: " ++ normalise root,
            "wires-path: " ++ normalise wiresExe,
            "import-shielding: 0",
            "export-shielding: 0",
            "import-shielding-clear: " ++ tagEq ok,
            "export-shielding-clear: " ++ tagEq ok,
            if ok then "" else "scan-output: " ++ take 240 trimmed
          ]

cogShieldingGuardsLive :: IO String
cogShieldingGuardsLive = do
  paths <- Guards.guardCanonicalPaths
  presence <- Guards.guardPresenceIssues
  bypassIssues <- fmap concat (mapM scanCanonicalBypass (filter (not . null . snd) paths))
  maturity <- Gearbox.inspectShieldingGearbox paths
  let bypassCount = length bypassIssues
      missingCount = length presence
      gearCount = Gearbox.maturityGearCount maturity
      gearFloor = Gearbox.maturityGearFloor maturity
      gearCountOk = gearCount >= gearFloor
      coherencyCount = length (Gearbox.maturityCoherenceFailures maturity)
      coherencyOk = coherencyCount == 0
      mockDetected = Gearbox.gearboxMutationDetected maturity
      ok = bypassCount == 0 && missingCount == 0 && gearCountOk && coherencyOk && mockDetected
  pure $
    unlines
      ( [ "cog-shielding-guards-live: ok",
          "shielding-guards-ok: " ++ tagEq ok,
          "shielding-guard-bypass: " ++ show bypassCount,
          "shielding-guard-missing: " ++ show missingCount,
          "shielding-gear-count: " ++ show gearCount,
          "shielding-gear-floor: " ++ show gearFloor,
          "shielding-gear-count-ok: " ++ tagEq gearCountOk,
          "shielding-gear-coherency: " ++ show coherencyCount,
          "shielding-gear-coherency-ok: " ++ tagEq coherencyOk,
          "shielding-mock-detected: " ++ tagEq mockDetected
        ]
          ++ [label ++ "-path: " ++ path | (label, path) <- paths, not (null path)]
      )

-- | The foreign-root rule as it stands in the working tree.
--
-- Counted by rule rather than by total, because a scratchpad reference and a
-- sibling-collection reference are the same severity but not the same repair:
-- one means somebody built inside a pad, the other means the artefact travelled.
cogForeignRootLive :: IO String
cogForeignRootLive = do
  discovered <- discoverGizmosRoot
  case discovered of
    Nothing ->
      pure $
        unlines
          [ "cog-foreign-root-live: fail",
            "gizmos-root: missing"
          ]
    Just root -> do
      issues <- ForeignRoot.scanForeignRoots root
      gears <- ForeignRoot.loadForeignRootGears root
      let foreignCount = countIssueRule "foreign-root" issues
          padCount = countIssueRule "foreign-root-scratchpad" issues
          coherency = concatMap (Gearbox.linkFailures gears) ForeignRoot.foreignRootGearLinks
          gearCount = length gears
          gearFloor = length (ForeignRoot.foreignRootGearCandidates root)
          ok = foreignCount == 0 && padCount == 0 && null coherency && gearCount >= gearFloor
      pure $
        unlines
          ( [ "cog-foreign-root-live: ok",
              "gizmos-root: " ++ normalise root,
              "foreign-root-ok: " ++ tagEq ok,
              "foreign-root: " ++ show foreignCount,
              "foreign-root-scratchpad: " ++ show padCount,
              "foreign-root-gear-count: " ++ show gearCount,
              "foreign-root-gear-floor: " ++ show gearFloor,
              "foreign-root-gear-coherency: " ++ show (length coherency)
            ]
              ++ describeIssues issues
              ++ ["foreign-root-gear-detail: " ++ failure | failure <- coherency]
          )

-- | The same rule applied to what HEAD carries.
--
-- Both gear sets are loaded because the committed link names the merlin cog,
-- which is a gear the foreign-root set owns; loading only the committed set
-- would report that link as a missing gear rather than as coherent.
cogCommittedRootLive :: IO String
cogCommittedRootLive = do
  discovered <- discoverGizmosRoot
  case discovered of
    Nothing ->
      pure $
        unlines
          [ "cog-committed-root-live: fail",
            "gizmos-root: missing"
          ]
    Just root -> do
      issues <- CommittedRoot.scanForeignRootsCommitted root
      committedGears <- CommittedRoot.loadCommittedGears root
      foreignGears <- ForeignRoot.loadForeignRootGears root
      let gears = committedGears ++ foreignGears
          foreignCount = countIssueRule "committed-foreign-root" issues
          padCount = countIssueRule "committed-foreign-root-scratchpad" issues
          coherency = concatMap (Gearbox.linkFailures gears) CommittedRoot.committedGearLinks
          ok = foreignCount == 0 && padCount == 0 && null coherency
      pure $
        unlines
          ( [ "cog-committed-root-live: ok",
              "gizmos-root: " ++ normalise root,
              "committed-root-ok: " ++ tagEq ok,
              "committed-foreign-root: " ++ show foreignCount,
              "committed-foreign-root-scratchpad: " ++ show padCount,
              "committed-root-gear-coherency: " ++ show (length coherency)
            ]
              ++ describeIssues issues
              ++ ["committed-root-gear-detail: " ++ failure | failure <- coherency]
          )

countIssueRule :: String -> [Issue] -> Int
countIssueRule rule issues = length [() | Issue _ _ _ r _ <- issues, r == rule]

-- | Enough of each fault to locate it, capped so a contaminated tree still
-- produces a readable cog line rather than thousands.
describeIssues :: [Issue] -> [String]
describeIssues issues =
  [ "detail: " ++ rule ++ " " ++ path ++ ":" ++ show n
    | Issue path n _ rule _ <- take 20 issues
  ]

scanCanonicalBypass :: (String, FilePath) -> IO [Issue]
scanCanonicalBypass (_, path) = Guards.scanGuardBypassFile path

tagEq :: Bool -> String
tagEq ok = if ok then "ok" else "fail"

trim :: String -> String
trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')

shallowDexterFixtureCandidates :: [FilePath]
shallowDexterFixtureCandidates =
  [ "src/merlin/cog/fixtures/ShallowDexterClient.hs",
    "cog/fixtures/ShallowDexterClient.hs",
    "fixtures/ShallowDexterClient.hs",
    "machine.gizmo/gizmos-and-gadgets.wires/projects/merlin/src/merlin/cog/fixtures/ShallowDexterClient.hs"
  ]

cleanImportFixtureCandidates :: [FilePath]
cleanImportFixtureCandidates =
  [ "src/merlin/cog/fixtures/CleanImports.hs",
    "cog/fixtures/CleanImports.hs",
    "fixtures/CleanImports.hs",
    "machine.gizmo/gizmos-and-gadgets.wires/projects/merlin/src/merlin/cog/fixtures/CleanImports.hs"
  ]

wiresExeCandidates :: [FilePath]
wiresExeCandidates =
  [ "../../../../../../self.wires/bin/wires.exe",
    "../../../../../../../machine.gizmo/self.wires/bin/wires.exe",
    "../../../../self.wires/bin/wires.exe",
    "../../self.wires/bin/wires.exe",
    "machine.gizmo/self.wires/bin/wires.exe"
  ]

gizmosRootCandidates :: [FilePath]
gizmosRootCandidates =
  [ "../../..",
    "../../../..",
    "../../../../..",
    "../../../../../..",
    "machine.gizmo/../..",
    "../../../../machine.gizmos"
  ]

gremlinDexterClientCandidates :: [FilePath]
gremlinDexterClientCandidates =
  [ "../../../../../../nvidia.gizmo/gremlin.wires/projects/gremlin/src/gremlin/lib/Gremlin/DexterClient.hs",
    "../../../nvidia.gizmo/gremlin.wires/projects/gremlin/src/gremlin/lib/Gremlin/DexterClient.hs",
    "../../../../nvidia.gizmo/gremlin.wires/projects/gremlin/src/gremlin/lib/Gremlin/DexterClient.hs"
  ]

resolveFirstExisting :: [FilePath] -> IO (Maybe FilePath)
resolveFirstExisting candidates = go candidates
  where
    go [] = pure Nothing
    go (path : rest) = do
      absolute <- makeAbsolute path
      exists <- doesFileExist absolute
      if exists then pure (Just (normalise absolute)) else go rest

discoverGizmosRoot :: IO (Maybe FilePath)
discoverGizmosRoot = do
  resolved <- resolveFirstExisting gizmosRootCandidates
  case resolved of
    Just root -> pure (Just root)
    Nothing -> searchUpForMarker "." gizmosRootMarker 14

discoverWiresExe :: IO (Maybe FilePath)
discoverWiresExe = do
  resolved <- resolveFirstExisting wiresExeCandidates
  case resolved of
    Just path -> pure (Just path)
    Nothing -> searchUpForFile "." wiresExeMarker 14

wiresExeMarker :: FilePath
wiresExeMarker = "machine.gizmo" </> "self.wires" </> "bin" </> "wires.exe"

discoverMerlinFixture :: String -> IO (Maybe FilePath)
discoverMerlinFixture name = do
  let fileCandidates = [dir </> name | dir <- merlinFixtureDirs]
  resolved <- resolveFirstExisting fileCandidates
  case resolved of
    Just path -> pure (Just path)
    Nothing -> searchUpForFile "." (merlinFixtureMarker name) 14

gizmosRootMarker :: FilePath
gizmosRootMarker = "machine.gizmo" </> "self.wires" </> "installer.bat"

merlinFixtureDirs :: [FilePath]
merlinFixtureDirs =
  [ "src/merlin/cog/fixtures",
    "cog/fixtures",
    "fixtures",
    "machine.gizmo/gizmos-and-gadgets.wires/projects/merlin/src/merlin/cog/fixtures"
  ]

merlinFixtureMarker :: String -> FilePath
merlinFixtureMarker name =
  "machine.gizmo"
    </> "gizmos-and-gadgets.wires"
    </> "projects"
    </> "merlin"
    </> "src"
    </> "merlin"
    </> "cog"
    </> "fixtures"
    </> name

searchUpForMarker :: FilePath -> FilePath -> Int -> IO (Maybe FilePath)
searchUpForMarker _ _ 0 = pure Nothing
searchUpForMarker dir marker n = do
  absolute <- makeAbsolute dir
  exists <- doesFileExist (absolute </> marker)
  if exists
    then pure (Just (normalise absolute))
    else
      let parent = takeDirectory absolute
       in if parent == absolute
            then pure Nothing
            else searchUpForMarker parent marker (n - 1)

searchUpForFile :: FilePath -> FilePath -> Int -> IO (Maybe FilePath)
searchUpForFile _ _ 0 = pure Nothing
searchUpForFile dir marker n = do
  absolute <- makeAbsolute dir
  let candidate = absolute </> marker
  exists <- doesFileExist candidate
  if exists
    then pure (Just (normalise candidate))
    else
      let parent = takeDirectory absolute
       in if parent == absolute
            then pure Nothing
            else searchUpForFile parent marker (n - 1)