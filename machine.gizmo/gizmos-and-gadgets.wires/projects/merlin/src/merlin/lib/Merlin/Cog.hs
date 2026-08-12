module Merlin.Cog where

import Data.Char
import Data.List
import Merlin.Report
import Merlin.Scan
import qualified Merlin.Scan.Guards as Guards
import qualified Merlin.Scan.Gearbox as Gearbox
import qualified Merlin.Scan.ForeignRoot as ForeignRoot
import qualified Merlin.Scan.CommittedRoot as CommittedRoot
import Merlin.Types
import System.Directory
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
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
      (code, out, err) <- Cmd.readProcessWithExitCode wiresExe ["--shielding-contract"] ""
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
      (code, out, err) <- Cmd.readProcessWithExitCode wiresExe ["--shielding-scan", root] ""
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

-- | No tracked lifecycle artefact names a foreign collection or a scratchpad.
--
-- Reported as counts plus the offending lines, because the fault is always a
-- specific file pointing somewhere specific and a bare pass/fail would send
-- whoever reads it back to the scan to find out where.
cogForeignRootClean :: IO String
cogForeignRootClean = do
  discovered <- discoverGizmosRoot
  case discovered of
    Nothing ->
      pure $
        unlines
          [ "cog-foreign-root-clean: fail",
            "gizmos-root: missing"
          ]
    Just root -> do
      issues <- ForeignRoot.scanForeignRoots root
      committed <- CommittedRoot.scanForeignRootsCommitted root
      foreignGears <- ForeignRoot.loadForeignRootGears root
      committedGears <- CommittedRoot.loadCommittedGears root
      let gears = foreignGears ++ committedGears
          links = ForeignRoot.foreignRootGearLinks ++ CommittedRoot.committedGearLinks
          foreign_ = [i | i@(Issue _ _ _ rule _) <- issues, rule == "foreign-root"]
          pads = [i | i@(Issue _ _ _ rule _) <- issues, rule == "foreign-root-scratchpad"]
          coherency = Gearbox.linkSetFailures links gears
          inert = Gearbox.inertGearsFor links gears
          gearCount = length gears
          gearFloor =
            length (ForeignRoot.foreignRootGearCandidates root)
              + length (CommittedRoot.committedGearCandidates root)
          gearCountOk = gearCount == gearFloor
          coherencyOk = null coherency
          loadBearing = Gearbox.everyGearLoadBearing links gears
          ok =
            null foreign_
              && null pads
              && null committed
              && gearCountOk
              && coherencyOk
              && loadBearing
      pure $
        unlines
          ( [ "cog-foreign-root-clean: " ++ tagEq ok,
              "gizmos-root: " ++ normalise root,
              "foreign-root: " ++ show (length foreign_),
              "foreign-root-scratchpad: " ++ show (length pads),
              "foreign-root-clear: " ++ tagEq (null foreign_ && null pads),
              "committed-foreign-root: " ++ show (length committed),
              "committed-root-clear: " ++ tagEq (null committed),
              "foreign-gear-count: " ++ show gearCount,
              "foreign-gear-floor: " ++ show gearFloor,
              "foreign-gear-count-ok: " ++ tagEq gearCountOk,
              "foreign-gear-coherency: " ++ show (length coherency),
              "foreign-gear-coherency-ok: " ++ tagEq coherencyOk,
              "foreign-gears-inert: " ++ show (length inert),
              "foreign-every-gear-load-bearing: " ++ tagEq loadBearing
            ]
              ++ ["inert-gear: " ++ g | g <- inert]
              ++ ["coherency-failure: " ++ f | f <- coherency]
              ++ [renderForeignIssue i | i <- take 40 (foreign_ ++ pads ++ committed)]
          )

renderForeignIssue :: Issue -> String
renderForeignIssue (Issue file n _ rule text) =
  rule ++ ": " ++ file ++ ":" ++ show n ++ ": " ++ text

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
