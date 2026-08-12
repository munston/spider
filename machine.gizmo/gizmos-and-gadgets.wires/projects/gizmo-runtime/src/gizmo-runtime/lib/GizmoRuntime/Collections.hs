module GizmoRuntime.Collections where

import Control.Exception
import Control.Monad
import Data.Char
import Data.List
import Data.Maybe
import qualified Data.Map.Strict as M
import GizmoRuntime.BinSurface
import GizmoRuntime.CabalProject
import GizmoRuntime.Model
import GizmoRuntime.Onepush
import qualified GizmoRuntime.Parser as Parser
import GizmoRuntime.InstallFreshness
import GizmoRuntime.Programs
import System.Directory
import System.Environment
import System.Exit
import System.IO
import System.FilePath
import qualified ReadWriteAndType as RW

deleteGizmoPath :: FilePath -> FilePath -> IO String
deleteGizmoPath file requested = do
  target <- resolveDeletableGizmoPath file requested
  removePathForcibly target
  pure ("deleted gizmo path: " ++ target ++ "\n")

-- | Regenerate one gadget's button lifecycle and phase sequences in place.
--
-- regenerateGadgetLifecycle was previously reachable only by creating, merging
-- or splitting a gadget, so a gadget whose phase sequences were empty or stale
-- could never be repaired without recreating it. An empty .build/build.buttons
-- means onepush runs no build steps at all and silently reports success, which
-- is how a stale binary can survive any number of green installs.
refreshGadgetLifecycle :: FilePath -> String -> IO String
refreshGadgetLifecycle file gadget = do
  g <- load file
  gd <- either fail pure (lookupGadget (GadgetName gadget) g)
  absWires <- regenerateGadgetLifecycle g gd gadget file (gadgetRoot gd) False
  pure ("refreshed gadget lifecycle: " ++ gadget ++ "\n  wires root: " ++ absWires ++ "\n")

refreshGizmoPath :: FilePath -> FilePath -> IO String
refreshGizmoPath file requested = do
  (name, target, authority, wiresRoot) <- resolveGeneratedGizmoPath file requested
  g <- load authority
  gadget <- either fail pure (lookupGadget (GadgetName name) g)
  _ <- regenerateGadgetLifecycle g gadget name authority wiresRoot False
  pure ("refreshed gizmo path: " ++ target ++ "\n")

-- Merge a source gizmo into the operating (target) gizmo: its gadget folder moves
-- in as a sibling, and its authority is folded into the target's. The source must
-- already use-gizmo the target (junctioned gizmos only). Cross-gizmo junctions that
-- pointed at the target collapse to intra-gizmo, and the now-redundant import is
-- dropped. The emptied source gizmo is dissolved.
-- ---------------------------------------------------------------------------
-- Gizmos-collection isolation operations.
--
-- The demarcation between separate bodies of work is the .gizmos collection
-- root: junctions only resolve between sibling gizmos, so isolating a gizmo
-- means moving it to another collection, and every collection must carry its
-- own machine gizmo (wires toolchain + this gate) for onepush and elliot.

-- | Resolve a sibling .gizmo folder in the operating collection without
-- requiring the generated-agent authority shape.
resolveSiblingGizmoPath :: FilePath -> FilePath -> IO (String, FilePath, FilePath, FilePath)
resolveSiblingGizmoPath file requested = do
  source <- load file
  let gizmosRoot = takeDirectory (gizmoRoot source)
      target = normalise (if isRelative requested then gizmosRoot </> requested else requested)
      base = takeFileName (dropTrailingPathSeparator target)
  name <- case stripSuffix ".gizmo" base of
    Just value -> validateSimpleName "gizmo" value >> pure value
    Nothing -> fail ("not a .gizmo folder: " ++ requested)
  let authority = target </> name ++ ".gadgets"
      wiresRoot = target </> name ++ ".wires"
  checkGizmoPathBoundary source gizmosRoot target
  authExists <- doesFileExist authority
  wiresExists <- doesDirectoryExist wiresRoot
  unless (authExists && wiresExists) $
    fail ("not an agent-shaped gizmo (expected " ++ name ++ ".gadgets and " ++ name ++ ".wires): " ++ target)
  pure (name, target, authority, wiresRoot)

-- | A gizmo is isolated when its only cross-gizmo imports resolve to the
-- collection's machine authority and no sibling gizmo imports it.
gizmoIsolationViolations :: FilePath -> FilePath -> IO (String, FilePath, [String])
gizmoIsolationViolations file requested = do
  (name, target, authority, _wires) <- resolveSiblingGizmoPath file requested
  source <- load file
  let gizmosRoot = takeDirectory (gizmoRoot source)
      machineAuthority = gizmosRoot </> "machine.gizmo" </> "machine.gadgets"
      targetBase = takeFileName (dropTrailingPathSeparator target)
  machineCanon <- canonicalizePath machineAuthority
  targetCanon <- canonicalizePath authority
  parsed <- Parser.parseGizmoFile authority >>= either (fail . Parser.renderParseError) pure
  foreignImports <-
    filterM
      (\(_, p) -> not <$> importsAuthority machineCanon p)
      (M.toList (gizmoImports parsed))
  let importViolations =
        [ "imports non-machine gizmo: " ++ alias ++ " (" ++ p ++ ")"
          | (alias, p) <- foreignImports
        ]
  siblings <- listDirectory gizmosRoot
  inbound <- fmap concat $ forM siblings $ \entry ->
    case stripSuffix ".gizmo" entry of
      Nothing -> pure []
      Just base
        | entry == targetBase -> pure []
        | otherwise -> do
            let sibAuthority = gizmosRoot </> entry </> base ++ ".gadgets"
            sibExists <- doesFileExist sibAuthority
            if not sibExists
              then pure []
              else do
                sib <- Parser.parseGizmoFile sibAuthority
                case sib of
                  Left _ -> pure []
                  Right sg -> do
                    hits <- authorityImportedBy targetCanon (gizmoImports sg)
                    pure ["imported by sibling gizmo: " ++ entry | hits]
  pure (name, target, importViolations ++ inbound)

checkGizmoIsolated :: FilePath -> FilePath -> IO String
checkGizmoIsolated file requested = do
  (name, target, violations) <- gizmoIsolationViolations file requested
  pure $
    if null violations
      then "gizmo isolated: " ++ name ++ " (" ++ target ++ ")\n"
      else unlines (("gizmo not isolated: " ++ name) : map ("- " ++) violations)

checkCollectionIntegrity :: FilePath -> IO String
checkCollectionIntegrity file = do
  source <- load file
  let collectionRoot = takeDirectory (gizmoRoot source)
  entries <- sort <$> listDirectory collectionRoot
  let authorities = mapMaybe (collectionAuthorityPath collectionRoot) entries
  findings <- concat <$> mapM checkCollectionAuthority authorities
  if null findings
    then pure ("collection integrity ok: " ++ collectionRoot ++ "\n")
    else fail (unlines ("collection integrity findings:" : findings))

collectionAuthorityPath :: FilePath -> FilePath -> Maybe FilePath
collectionAuthorityPath collectionRoot entry = do
  name <- stripSuffix ".gizmo" entry
  pure (collectionRoot </> entry </> name ++ ".gadgets")

checkCollectionAuthority :: FilePath -> IO [String]
checkCollectionAuthority authority = do
  exists <- doesFileExist authority
  if not exists
    then pure ["missing gizmo authority: " ++ authority]
    else do
      result <- try (load authority >>= checkGizmo) :: IO (Either SomeException String)
      pure $
        case result of
          Left err -> [authority ++ ": " ++ displayException err]
          Right _ -> []

-- | Provision a fresh .gizmos collection in one of two explicit forms.
--
-- The machine form preserves the original source-bearing collection. The
-- micron form is deliberately source-free: its only provisioned payload is
-- the self-contained Micron executable at @bin/llambda-micron.exe@.
-- LLAMBDA-DESIGN:COLLECTION-TWO-MODES
createGizmosRoot :: FilePath -> FilePath -> String -> IO String
createGizmosRoot file requested mode = do
  source <- load file
  let sourceRoot = takeDirectory (gizmoRoot source)
      target = normalise (if isRelative requested then takeDirectory sourceRoot </> requested else requested)
      base = takeFileName (dropTrailingPathSeparator target)
  unless (".gizmos" `isSuffixOf` base) $
    fail ("gizmos collection root must end in .gizmos: " ++ requested)
  unless (mode `elem` ["machine", "micron"]) $
    fail ("unknown gizmos creation mode: " ++ mode ++ " (expected machine or micron)")
  existing <- doesDirectoryExist target
  when existing $ do
    entries <- listDirectory target
    unless (null entries) (fail ("target gizmos root already exists and is not empty: " ++ target))
  createDirectoryIfMissing True target
  case mode of
    "machine" -> provisionMachineCollection sourceRoot target
    "micron" -> provisionMicronCollection sourceRoot target
    _ -> fail "unreachable gizmos creation mode"

provisionMachineCollection :: FilePath -> FilePath -> IO String
provisionMachineCollection sourceRoot target = do
  let sourceMachine = sourceRoot </> "machine.gizmo"
  machineExists <- doesDirectoryExist sourceMachine
  unless machineExists (fail ("source collection has no machine.gizmo: " ++ sourceRoot))
  copyDirectoryExcluding ["dist-newstyle"] sourceMachine (target </> "machine.gizmo")
  forM_ ["installer.bat", "installer.sh", "uninstaller.bat", "uninstaller.sh"] $ \endpoint -> do
    has <- doesFileExist (sourceRoot </> endpoint)
    when has (copyFile (sourceRoot </> endpoint) (target </> endpoint))
  pure $
    unlines
      [ "created gizmos collection: " ++ target,
        "mode: machine",
        "machine gizmo copied (dist-newstyle excluded; installed bins included)",
        "next: run " ++ (target </> "installer.bat") ++ " to verify the collection"
      ]

provisionMicronCollection :: FilePath -> FilePath -> IO String
provisionMicronCollection sourceRoot target = do
  micron <- locateMicronBinary sourceRoot
  let targetBin = target </> "bin"
      targetMicron = targetBin </> "llambda-micron.exe"
  createDirectoryIfMissing True targetBin
  copyFile micron targetMicron
  pure $
    unlines
      [ "created gizmos collection: " ++ target,
        "mode: micron",
        "micron copied: " ++ targetMicron
      ]

locateMicronBinary :: FilePath -> IO FilePath
locateMicronBinary sourceRoot = do
  let candidates =
        [ sourceRoot </> "bin" </> "llambda-micron.exe",
          sourceRoot </> "llambda-site.gizmo" </> "llambda-micron.wires" </> "bin" </> "llambda-micron.exe"
        ]
  present <- filterM doesFileExist candidates
  case present of
    micron : _ -> pure micron
    [] -> fail ("llambda-micron.exe is not installed in the source collection: " ++ sourceRoot)

-- | Move an isolated gizmo to another collection that already carries a
-- machine gizmo, then regenerate its lifecycle against the destination gate.
moveGizmoToRoot :: FilePath -> FilePath -> FilePath -> IO String
moveGizmoToRoot file requested requestedRoot = do
  (name, target, violations) <- gizmoIsolationViolations file requested
  unless (null violations) $
    fail (unlines (("move-gizmo refuses; gizmo not isolated: " ++ name) : map ("- " ++) violations))
  source <- load file
  let sourceRoot = takeDirectory (gizmoRoot source)
      destRoot = normalise (if isRelative requestedRoot then takeDirectory sourceRoot </> requestedRoot else requestedRoot)
      destMachine = destRoot </> "machine.gizmo" </> "machine.gadgets"
      destGizmo = destRoot </> takeFileName (dropTrailingPathSeparator target)
  machineExists <- doesFileExist destMachine
  unless machineExists $
    fail ("target gizmos root has no machine gizmo (run create-gizmos-root first): " ++ destRoot)
  destExists <- doesDirectoryExist destGizmo
  when destExists (fail ("target collection already contains: " ++ destGizmo))
  renamePath target destGizmo
  refreshed <- refreshGizmoPath destMachine (takeFileName destGizmo)
  pure $
    unlines
      [ "moved gizmo: " ++ target ++ " -> " ++ destGizmo,
        RW.trimTrailing refreshed
      ]

-- | Bring another collection's machine gizmo up to date with the operating
-- one: replace it with a fresh copy of the operating machine (sources and
-- installed bins, dist-newstyle excluded), preserving the destination's
-- elliot.config interface state, and refresh the collection endpoints.
-- The destination installer must run afterwards to rebuild against the
-- synced sources.
syncMachine :: FilePath -> FilePath -> IO String
syncMachine file requestedRoot = do
  source <- load file
  let sourceRoot = takeDirectory (gizmoRoot source)
      destRoot = normalise (if isRelative requestedRoot then takeDirectory sourceRoot </> requestedRoot else requestedRoot)
      base = takeFileName (dropTrailingPathSeparator destRoot)
      sourceMachine = sourceRoot </> "machine.gizmo"
      destMachine = destRoot </> "machine.gizmo"
      destConfig = destMachine </> "elliot.config"
  unless (".gizmos" `isSuffixOf` base) $
    fail ("sync-machine target must be a .gizmos collection root: " ++ requestedRoot)
  destExists <- doesDirectoryExist destRoot
  unless destExists (fail ("target gizmos root does not exist: " ++ destRoot))
  sourceCanon <- canonicalizePath sourceRoot
  destCanon <- canonicalizePath destRoot
  when (sourceCanon == destCanon) $
    fail "sync-machine target is the operating collection itself"
  machineExists <- doesDirectoryExist destMachine
  unless machineExists $
    fail ("target has no machine.gizmo (use create-gizmos-root for a fresh collection): " ++ destRoot)
  hadConfig <- doesFileExist destConfig
  preserved <- if hadConfig then Just <$> RW.readFileStrict destConfig else pure Nothing
  removePathForcibly destMachine
  copyDirectoryExcluding ["dist-newstyle"] sourceMachine destMachine
  case preserved of
    Just text -> RW.writeFileTextAs destConfig text
    Nothing -> pure ()
  forM_ ["installer.bat", "installer.sh", "uninstaller.bat", "uninstaller.sh"] $ \endpoint -> do
    has <- doesFileExist (sourceRoot </> endpoint)
    when has (copyFile (sourceRoot </> endpoint) (destRoot </> endpoint))
  pure $
    unlines
      [ "synced machine gizmo: " ++ sourceMachine ++ " -> " ++ destMachine,
        "destination elliot.config preserved: " ++ (if hadConfig then "yes" else "no (copied from source)"),
        "collection endpoints refreshed (installer/uninstaller)",
        "next: run " ++ (destRoot </> "installer.bat") ++ " to rebuild the synced machine"
      ]

copyDirectoryExcluding :: [String] -> FilePath -> FilePath -> IO ()
copyDirectoryExcluding excludedNames src dest = do
  createDirectoryIfMissing True dest
  entries <- listDirectory src
  forM_ entries $ \entry ->
    unless (entry `elem` excludedNames) $ do
      let s = src </> entry
          d = dest </> entry
      isDir <- doesDirectoryExist s
      if isDir
        then copyDirectoryExcluding excludedNames s d
        else copyFile s d

mergeGizmo :: FilePath -> FilePath -> IO String
mergeGizmo file requested = do
  target <- load file
  let targetGizmoDir = gizmoRoot target
      gizmosRoot = takeDirectory targetGizmoDir
      sourceDir = normalise (if isRelative requested then gizmosRoot </> requested else requested)
      sourceBase = takeFileName (dropTrailingPathSeparator sourceDir)
  name <- case stripSuffix ".gizmo" sourceBase of
    Just value -> validateSimpleName "gizmo" value >> pure value
    Nothing -> fail ("refusing to merge path that is not a .gizmo folder: " ++ requested)
  let sourceAuthority = sourceDir </> name ++ ".gadgets"
      sourceWires = sourceDir </> name ++ ".wires"
      movedWires = targetGizmoDir </> name ++ ".wires"
  checkGizmoPathBoundary target gizmosRoot sourceDir
  parsedSource <- Parser.parseGizmoFile sourceAuthority >>= either (fail . Parser.renderParseError) pure
  let sourceGadgets = M.keys (gizmoGadgets parsedSource)
  when (length sourceGadgets > 1) $
    fail
      ( "merge-gizmo refuses multi-gadget source "
          ++ sourceBase
          ++ "; use merge-gadget for a single gadget or merge-gizmo-all for a whole-gizmo fold"
      )
  when (M.member (GadgetName name) (gizmoGadgets target)) $
    fail ("target gizmo already has a gadget named " ++ name)
  movedExists <- doesDirectoryExist movedWires
  when movedExists (fail ("target already contains a gadget folder: " ++ movedWires))
  targetAuthCanon <- canonicalizePath file
  sourceAuthCanon <- canonicalizePath sourceAuthority
  aliasesToTarget <-
    map fst
      <$> filterM (\(_, p) -> importsAuthority targetAuthCanon p) (M.toList (gizmoImports parsedSource))
  sourceText <- RW.readFileStrict sourceAuthority
  let sourceGizmoName = unGizmoName (gizmoName parsedSource)
      (gadgetLines, _) = partitionGadgetLines name (lines sourceText)
      cleanedLines =
        filter (not . isSplitFromComment) . filter (not . isMergedFromComment) $ gadgetLines
  when (null cleanedLines) (fail ("no authority lines found for gadget: " ++ name))
  let targetGadgets = M.keys (gizmoGadgets target)
      (foldedLines, needsSourceImport) =
        requalifyMergeGadget aliasesToTarget sourceGizmoName targetGadgets sourceGadgets cleanedLines
  requireJunctionedGizmos targetAuthCanon sourceAuthCanon (gizmoImports target) (gizmoImports parsedSource)
  when (null aliasesToTarget) $
    fail
      ( "merge-gizmo requires the source gizmo to already use-gizmo the target authority"
          ++ " (junctioned gizmos only; otherwise essential libraries or binaries are lost): "
          ++ file
      )
  when needsSourceImport $
    fail ("merge-gizmo cannot fold a gadget that still needs a use-gizmo import back to the source being dissolved: " ++ sourceGizmoName)
  when (junctionsNeedTargetImport cleanedLines targetGadgets aliasesToTarget) $
    fail
      ( "merge-gizmo refuses: gadget junctions reference the target via a use-gizmo alias"
          ++ " but the source gizmo does not import the target authority"
      )
  -- Move the gadget folder and side files into the target gizmo, then dissolve.
  renamePath sourceWires movedWires
  moveIfExists (sourceDir </> name ++ ".bat") (targetGizmoDir </> name ++ ".bat")
  moveIfExists (sourceDir </> name ++ ".config") (targetGizmoDir </> name ++ ".config")
  appendFile file $
    unlines
      ( "" :
          divisionComment "merge-gizmo" name Nothing
            : ("# merged from " ++ name ++ ".gizmo")
            : foldedLines
      )
  -- Recompute the moved gadget's cabal.project so cross-gizmo deps get the correct
  -- relative (../) path from the target gizmo location.
  _ <- writeEffectiveCabalFor file name
  folded <- load file
  movedGadget <- either fail pure (lookupGadget (GadgetName name) folded)
  absWires <- regenerateGadgetLifecycle folded movedGadget name file movedWires False
  removePathForcibly sourceDir
  check <- load file >>= checkGizmo
  pure $
    unlines
      [ "merged gizmo: " ++ name,
        "into authority: " ++ file,
        "moved gadget: " ++ movedWires,
        "collapsed imports: " ++ (if null aliasesToTarget then "(none)" else unwords aliasesToTarget),
        "phase sequences validated under: " ++ absWires,
        RW.trimTrailing check
      ]


withGizmoTransaction :: String -> [FilePath] -> IO a -> IO a
withGizmoTransaction label paths action = mask $ \restore -> do
  let uniquePaths = nub paths
      collectionRoot = takeDirectory (head uniquePaths)
      backupRoot = collectionRoot </> ".gizmo-runtime-transaction-" ++ label
  stale <- doesPathExist backupRoot
  when stale (fail ("structural transaction already exists: " ++ backupRoot))
  createDirectory backupRoot
  snapshots <- forM (zip [0 :: Int ..] uniquePaths) $ \(index, path) -> do
    exists <- doesDirectoryExist path
    let backup = backupRoot </> show index
    when exists (copyDirectoryExcluding [] path backup)
    pure (path, backup, exists)
  let cleanup = removePathForcibly backupRoot
      rollback = do
        forM_ snapshots $ \(path, backup, existed) -> do
          current <- doesPathExist path
          when current (removePathForcibly path)
          when existed (copyDirectoryExcluding [] backup path)
        cleanup
  result <- restore action `onException` rollback
  cleanup
  pure result
