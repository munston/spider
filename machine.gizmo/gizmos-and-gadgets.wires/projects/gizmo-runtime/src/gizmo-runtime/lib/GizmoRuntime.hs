{-# LANGUAGE ScopedTypeVariables #-}
module GizmoRuntime where

import Control.Exception
import Control.Monad
import Data.Char
import Data.List
import Data.Maybe
import qualified Data.Map.Strict as M
import GizmoRuntime.BinSurface
import GizmoRuntime.CabalProject
import qualified GizmoRuntime.Context as Context
import GizmoRuntime.Model
import GizmoRuntime.Onepush
import qualified GizmoRuntime.Parser as Parser
import GizmoRuntime.InstallFreshness
import GizmoRuntime.Programs
import qualified ReadWriteAndType as RW
import System.Directory
import System.Environment
import System.Exit
import System.IO
import System.FilePath

-- Entry point used by Wires go-is.
go :: String -> [String] -> IO String
go option args = do
  out <- dispatch (option : args)
  pure out

cliMain :: IO ()
cliMain = getArgs >>= dispatch >>= putStr

dispatch :: [String] -> IO String
dispatch ["help"] = pure usage
dispatch ["inspect", file] = load file >>= pure . describeGizmo
dispatch ["context", file, gadget] = loadContext file gadget >>= pure . Context.renderGadgetContext
dispatch ["plan", file, gadget] = loadPlan file gadget >>= pure . renderFullPlan
dispatch ["render-cabal", file, gadget] = renderEffectiveCabal file gadget
dispatch ["validate-cabal", file, gadget, cabal] = validateEffectiveCabal file gadget cabal
dispatch ["render-bin-surface", file, gadget] = loadPlan file gadget >>= pure . renderBinSurface
dispatch ["resolve-program", file, gadget, prog] = do
  g <- load file
  resolveProgram g (GadgetName gadget) (ExeName prog) >>= either fail (pure . renderProgramResolution)
dispatch ["resolve-program-path", file, gadget, prog] = do
  g <- load file
  resolution <- resolveProgram g (GadgetName gadget) (ExeName prog) >>= either fail pure
  path <- makeAbsolute (resolvedPath resolution)
  pure (path ++ "\n")
dispatch ("run-program" : file : gadget : prog : args) = do
  g <- load file
  consumer <- either fail pure (lookupGadget (GadgetName gadget) g)
  resolution <- resolveProgram g (GadgetName gadget) (ExeName prog) >>= either fail pure
  code <- runProgram (resolvedPath resolution) (gadgetRoot consumer) args
  case code of
    ExitSuccess -> pure ""
    ExitFailure n -> fail ("program " ++ prog ++ " exited with code " ++ show n)
dispatch ("run-program-in" : file : gadget : prog : workdir : args) = do
  g <- load file
  resolution <- resolveProgram g (GadgetName gadget) (ExeName prog) >>= either fail pure
  absoluteProgram <- makeAbsolute (resolvedPath resolution)
  absoluteWorkdir <- makeAbsolute workdir
  workdirOk <- doesDirectoryExist absoluteWorkdir
  unless workdirOk (fail ("program workdir is not a directory: " ++ absoluteWorkdir))
  code <- runProgram absoluteProgram absoluteWorkdir args
  case code of
    ExitSuccess -> pure ""
    ExitFailure n -> fail ("program " ++ prog ++ " exited with code " ++ show n)
dispatch ["locate-onepush", file, gadget] = do
  g <- load file
  resolved <- either fail pure (lookupGadget (GadgetName gadget) g)
  located <- locateOnepush resolved
  either fail (pure . renderOnepushLocation) located
dispatch ["locate-onepush", target] = do
  let gadget = gadgetFromWiresRoot target
  exists <- doesDirectoryExist (gadgetRoot gadget)
  if not exists
    then fail ("not a directory: " ++ target)
    else locateOnepush gadget >>= either fail (pure . renderOnepushLocation)
dispatch ["locate-endpoint", file, gadget, endpoint] = do
  validateEndpoint endpoint
  g <- load file
  resolved <- either fail pure (lookupGadget (GadgetName gadget) g)
  initial <- locateEndpoint endpoint resolved >>= either fail pure
  located <-
    case (endpoint, onepushResolved initial) of
      ("uninstaller", Nothing) -> do
        -- Uninstall is a required generated lifecycle endpoint.  Discovery is
        -- the collection uninstaller's preflight, so repairing it here keeps
        -- that protected bootstrap script useful even after a clean checkout
        -- or a partial install removed generated gadget scripts.
        writeGadgetLifecycleEndpoints file gadget (gadgetRoot resolved)
        locateEndpoint endpoint resolved >>= either fail pure
      _ -> pure initial
  pure ("endpoint: " ++ endpoint ++ "\n" ++ renderOnepushLocation located)
dispatch ("gadget-onepush" : file : gadget : args) = runGadgetEndpointWithButtons file gadget args
dispatch ("gadget-install" : file : gadget : args) = runGadgetEndpoint "installer" file gadget args
dispatch ("gadget-uninstall" : file : gadget : args) = runGadgetEndpoint "uninstaller" file gadget args
dispatch ["guard-reachable-path", file, gadget, path] = do
  context <- loadContext file gadget
  case Context.guardReachablePath context path of
    Left e -> fail e
    Right resolved -> pure (resolved ++ "\n")
dispatch ["guard-path", file, gadget, path] = do
  context <- loadContext file gadget
  case Context.guardOwnedPath context path of
    Left e -> fail e
    Right resolved -> pure (resolved ++ "\n")
dispatch ["check", file] = load file >>= checkGizmo
dispatch ["check-install-freshness", file, gadget] = checkInstallFreshnessReport file gadget
dispatch ["bin-fresh", file, gadget, exe] = checkBinFreshnessReport file gadget exe
dispatch ["refresh-all", file] = refreshAll file
dispatch ["refresh-collection", file] = refreshCollection file
dispatch ["write-cabal", file, gadget, out] = do
  plan <- loadPlan file gadget
  ensureDefinitiveCabalTarget plan out
  rendered <- renderRewrittenEffectiveCabal out plan
  createDirectoryIfMissing True (takeDirectory out)
  writeFile out rendered
  pure ("wrote " ++ out ++ "\n")
dispatch ["write-cabal", file, gadget] = writeEffectiveCabalFor file gadget
dispatch ["create-agent-gizmo", file, consumer, name, engine] =
  createAgentGizmo file consumer name engine
dispatch ["create-gizmo-from-wires", file, sourceWires, gizmoName, gadgetName] =
  createGizmoFromWires file sourceWires gizmoName gadgetName
dispatch ["create-gadget-from-wires", file, sourceWires, gadgetName] =
  createGadgetFromWires file sourceWires gadgetName
dispatch ["register-gadget", file, gadgetName] =
  registerGadget file gadgetName
dispatch ["delete-gizmo-path", file, path] =
  deleteGizmoPath file path
dispatch ["refresh-gizmo-path", file, path] =
  refreshGizmoPath file path
dispatch ["refresh-gadget-lifecycle", file, gadget] =
  refreshGadgetLifecycle file gadget
dispatch ["check-gizmo-isolated", file, path] =
  checkGizmoIsolated file path
dispatch ["check-collection-integrity", file] =
  checkCollectionIntegrity file
dispatch ["create-gizmos-root", file, path] =
  createGizmosRoot file path "machine"
dispatch ["create-gizmos-root", file, path, mode] =
  createGizmosRoot file path mode
dispatch ["move-gizmo", file, path, targetRoot] =
  moveGizmoToRoot file path targetRoot
dispatch ["sync-machine", file, targetRoot] =
  syncMachine file targetRoot
dispatch ["merge-gizmo", file, path] =
  mergeGizmo file path
dispatch ["split-gadget", file, gadget] =
  splitGadget file gadget
dispatch ["delete-gadget", file, gadget] =
  deleteGadget file gadget
dispatch ["rename-gizmo", file, newName] =
  renameGizmo file newName
dispatch ["rename-gadget", file, gadget, newName] =
  renameGadget file gadget newName
dispatch ["rename-package", file, gadget, packageName, newName] =
  renamePackage file gadget packageName newName
dispatch ["move-package", file, packageName, fromGadget, toGadget] =
  movePackage file packageName fromGadget toGadget
dispatch ["discover-divisions", file] =
  discoverDivisions file
dispatch ["merge-gadget", targetFile, sourceFile, gadget] =
  mergeGadget targetFile sourceFile gadget
dispatch ["clean", file] = cleanGizmo file
dispatch ["clean", file, gadget] = cleanGadget file gadget
dispatch ["install", file] = installGizmo file
dispatch ["install", file, gadget] = installGadget file gadget
dispatch xs = fail ("unknown gizmo-runtime command: " ++ unwords xs ++ "\n" ++ usage)

usage :: String
usage = unlines
  [ "gizmo-runtime commands:",
    "  inspect <file.gadgets>",
    "  check <file.gadgets>",
    "  check-install-freshness <file.gadgets> <gadget>  (artefact vs source timestamps)",
    "  bin-fresh <file.gadgets> <gadget> <exe>           (exit ok when one bin is fresh; fail if stale/missing)",
    "  refresh-all <file.gadgets>              (rebuild stale/missing bins via gate onepush)",
    "  refresh-collection <file.gadgets>     (refresh-all for every gizmo under machine.gizmos/)",
    "  context <file.gadgets> <consumer-gadget>",
    "  plan <file.gadgets> <consumer-gadget>",
    "  render-cabal <file.gadgets> <consumer-gadget>",
    "  validate-cabal <file.gadgets> <consumer-gadget> <cabal.project>",
    "  write-cabal <file.gadgets> <consumer-gadget>",
    "  write-cabal <file.gadgets> <consumer-gadget> <declared-cabal.project>",
    "  create-agent-gizmo <file.gadgets> <consumer-gadget> <name> <engine>",
    "  create-gizmo-from-wires <file.gadgets> <path-to.wires> <gizmo-name> <gadget-name>",
    "  create-gadget-from-wires <file.gadgets> <path-to.wires> <gadget-name>",
    "  delete-gizmo-path <file.gadgets> <path-to.gizmo>",
    "  refresh-gizmo-path <file.gadgets> <path-to.gizmo>",
    "  refresh-gadget-lifecycle <file.gadgets> <gadget>   (regenerate buttons and phase sequences)",
    "  check-gizmo-isolated <file.gadgets> <path-to.gizmo>   (only machine imports; no sibling imports it)",
    "  check-collection-integrity <file.gadgets>          (validate every authority and cross-gizmo junction)",
    "  create-gizmos-root <file.gadgets> <path-to-new.gizmos> (fresh collection: machine gizmo + endpoints)",
    "  move-gizmo <file.gadgets> <path-to.gizmo> <path-to-target.gizmos> (isolation-checked move + refresh)",
    "  sync-machine <file.gadgets> <path-to-target.gizmos>  (re-copy machine gizmo + endpoints into a drifted collection)",
    "  merge-gizmo <file.gadgets> <path-to-source.gizmo>",
    "  split-gadget <file.gadgets> <gadget>",
    "  delete-gadget <file.gadgets> <gadget>            (refuse while any collection consumer remains)",
    "  rename-gizmo <file.gadgets> <new-name>            (update authority, paths and all consumers)",
    "  rename-gadget <file.gadgets> <gadget> <new-name>  (update root, descriptor and all consumers)",
    "  rename-package <file.gadgets> <gadget> <package> <new-name> (update package root and source descriptors)",
    "  move-package <file.gadgets> <package> <from-gadget> <to-gadget> (refused across unjunctioned gizmos)",
    "  discover-divisions <file.gadgets>   (list merge-restorable gizmo divisions)",
    "  merge-gadget <target.gadgets> <source.gadgets> <gadget>",
    "  clean <file.gadgets> [<gadget>]      (remove dist-newstyle and bin dirs; reinstall via installer)",
    "  install <file.gadgets> [<gadget>]    (inverse of clean: bootstrap toolchain, onepush the rest)",
    "  render-bin-surface <file.gadgets> <consumer-gadget>",
    "  resolve-program <file.gadgets> <consumer-gadget> <program>",
    "  resolve-program-path <file.gadgets> <consumer-gadget> <program>",
    "  run-program <file.gadgets> <consumer-gadget> <program> [args...]",
    "  run-program-in <file.gadgets> <consumer-gadget> <program> <workdir> [args...]",
    "  guard-path <file.gadgets> <consumer-gadget> <path>",
    "  locate-onepush <file.gadgets> <gadget>",
    "  locate-onepush <gadget.wires>            (bare wires target; no gizmo)",
    "  locate-endpoint <file.gadgets> <gadget> <onepush|installer|uninstaller>",
    "  gadget-onepush <file.gadgets> <gadget> [args...]     (cwd=gadget root, run its onepush)",
    "  gadget-install <file.gadgets> <gadget> [args...]     (run its installer)",
    "  gadget-uninstall <file.gadgets> <gadget> [args...]   (run its uninstaller)",
    "",
    "A .gizmos folder contains .gizmo folders.",
    "A .gizmo folder contains a .gadgets authority file and sibling .wires gadgets.",
    "A gadget is a .wires folder containing one internal Wires project.",
    "The runtime is a capability gate over gadget roots, Cabal views, scoped bin surfaces, and edit routes.",
    "Binary junctions render explicit scoped bin surfaces for a selected gadget context.",
    "It does not mutate user, system, or process PATH.",
    "It does not copy source, merge gadget roots, or make internal packages into gadgets."
  ]

createAgentGizmo :: FilePath -> String -> String -> String -> IO String
createAgentGizmo file consumer name engine = do
  validateSimpleName "gizmo" name
  validateSimpleName "engine" engine
  source <- load file
  consumerGadget <- either fail pure (lookupGadget (GadgetName consumer) source)
  let gizmosRoot = takeDirectory (gizmoRoot source)
      gizmoDir = gizmosRoot </> name ++ ".gizmo"
      auth = gizmoDir </> name ++ ".gadgets"
      wiresRoot = gizmoDir </> name ++ ".wires"
      cabalProject = name ++ ".wires/projects/" ++ engine ++ "/cabal.project"
      packageRelative = engine </> "src" </> engine
  exists <- doesDirectoryExist gizmoDir
  whenExists exists ("gizmo already exists: " ++ gizmoDir)
  createDirectoryIfMissing True wiresRoot
  writeFile auth (agentGizmoAuthority name engine cabalProject)
  runGrantedProgram source consumerGadget (GadgetName consumer) "garrage" ["create", wiresRoot, engine]
  runGrantedProgram source consumerGadget (GadgetName consumer) "gofur" ["gen-exe", wiresRoot, packageRelative, "."]
  writeDefinitiveCabal auth name
  absWires <- regenerateGadgetLifecycle source consumerGadget name auth wiresRoot False
  runGrantedProgram source consumerGadget (GadgetName consumer) "buttons" [absWires </> ".build" </> "build.buttons"]
  runGrantedProgram source consumerGadget (GadgetName consumer) "buttons" [absWires </> ".install" </> "install.buttons"]
  check <- load auth >>= checkGizmo
  validation <- validateEffectiveCabal auth name (gizmoDir </> cabalProject)
  pure $
    unlines
      [ "created agent gizmo: " ++ name,
        "engine project: " ++ engine,
        "authority: " ++ auth,
        "wires-root: " ++ wiresRoot,
        trimLine check,
        trimLine validation
      ]

createGizmoFromWires :: FilePath -> FilePath -> String -> String -> IO String
createGizmoFromWires file sourceWires gizmoName gadgetName = do
  validateSimpleName "gizmo" gizmoName
  validateSimpleName "gadget" gadgetName
  source <- load file
  let gizmosRoot = takeDirectory (gizmoRoot source)
      gizmoDir = gizmosRoot </> gizmoName ++ ".gizmo"
      auth = gizmoDir </> gizmoName ++ ".gadgets"
      wiresRoot = gizmoDir </> gadgetName ++ ".wires"
  exists <- doesDirectoryExist gizmoDir
  whenExists exists ("gizmo already exists: " ++ gizmoDir)
  sourceRoot <- resolveExistingWiresRoot sourceWires
  createDirectoryIfMissing True gizmoDir
  copyDirectoryExcluding generatedLifecycleNames sourceRoot wiresRoot
  cabalRel <- inferGadgetCabalProject wiresRoot gadgetName
  packageRoots <- inferEstablishPackageRoots wiresRoot
  exes <- concat <$> mapM packageExecutables packageRoots
  ensureStandardButtonPlans packageRoots
  createDirectoryIfMissing True (wiresRoot </> "bin")
  authorityText <- renderEstablishedGizmoAuthority gizmoName gadgetName wiresRoot cabalRel packageRoots
  writeFile auth authorityText
  established <- load auth
  gadget <- either fail pure (lookupGadget (GadgetName gadgetName) established)
  _ <- writeEffectiveCabalFor auth gadgetName
  absWires <- regenerateGadgetLifecycle established gadget gadgetName auth wiresRoot False
  runGrantedProgram established gadget (GadgetName gadgetName) "buttons" [absWires </> ".build" </> "build.buttons"]
  runGrantedProgram established gadget (GadgetName gadgetName) "buttons" [absWires </> ".install" </> "install.buttons"]
  check <- load auth >>= checkGizmo
  pure $
    unlines
      [ "created gizmo from wires: " ++ gizmoName,
        "gadget: " ++ gadgetName,
        "source-wires: " ++ sourceRoot,
        "authority: " ++ auth,
        "wires-root: " ++ wiresRoot,
        "package roots: " ++ unwords (map (makeRelative wiresRoot) packageRoots),
        "phase sequences validated under: " ++ absWires,
        trimLine check
      ]

-- | Declare a wires root that is already in place as a gadget.
--
-- create-gadget-from-wires copies a tree in from elsewhere and refuses when the
-- destination already exists, which is right: copying a directory onto itself
-- would destroy it. But a tree dropped directly into a gizmo has nothing to
-- copy and still needs declaring, and hand-editing the authority skips the
-- inference, lifecycle generation and integrity check that make a gadget real.
-- This registers what is already there.
-- | Give every executable-producing package the two-tier deploy scripts.
--
-- The flip-flop -- a top tier rebuilt by the bootstrap tier and vice versa -- is
-- what lets a tool rebuild itself, and it must exist wherever a tool might one
-- day have to. Refactoring a refactoring tool is the sharp case, but any gadget
-- shipping an executable can reach it.
--
-- Generated rather than hand written, because these encode the package's depth,
-- its junctioned dependencies and its executable names, all of which only the
-- junction plan knows.
ensureBootstrapDeploy :: Gizmo -> Gadget -> [FilePath] -> IO ()
ensureBootstrapDeploy g gadget packageRoots = do
  plan <- either fail pure (junctionPlanFor g (gadgetName gadget))
  let collectionRoot = takeDirectory (gizmoRoot g)
      gadgetDir = gadgetRoot gadget
  forM_ packageRoots $ \packageRoot -> do
    exes <- packageExecutables packageRoot
    unless (null exes) $ do
      writeBootstrapProject packageRoot (planLibraryPaths plan) packageRoots
      forM_ [("top", gadgetDir </> "bin"), ("projects", gadgetDir </> "projects" </> "bin")] $
        \(tier, destination) -> do
          writeFile
            (packageRoot </> "deploy-to-" ++ tier ++ ".bat")
            (renderDeployScript collectionRoot packageRoot destination exes tier)
          writeFile
            (packageRoot </> "deploy-to-" ++ tier ++ ".buttons")
            ("deploy-to-" ++ tier ++ ".bat\r\n")

packageExecutables :: FilePath -> IO [String]
packageExecutables packageRoot = do
  cabals <- findImmediateExtensionFiles packageRoot ".cabal"
  case cabals of
    [] -> pure []
    (path : _) -> do
      text <- readFile' path
      pure [name | row <- lines text, ("executable" : name : _) <- [words (trimLine row)]]

-- | A project file scoped to just what this package needs to build alone.
--
-- Separate from the gadget's junction-planned cabal.project on purpose: this one
-- must work before any gadget tooling exists, which is what a bootstrap is.
-- | Write a package's cabal.project with every entry relative to the file.
--
-- The paths must be relative, because this file is part of the collection and
-- travels with it: an absolute root pins the tree to the machine that generated
-- it, so a shipped or moved collection builds against directories that are not
-- there. Relative roots also keep the entries short, which matters on Windows
-- where the deepest generated paths already approach the 260-character ceiling.
--
-- Note this cannot use System.FilePath.makeRelative, which returns the target
-- unchanged when it does not sit beneath the base and never produces a parent
-- step. Junctioned libraries are in sibling gadgets, so that is every one of
-- them, and the result was a file full of absolute paths.
writeBootstrapProject :: FilePath -> [FilePath] -> [FilePath] -> IO ()
writeBootstrapProject packageRoot junctionLibs siblings = do
  base <- normalizeForCompare packageRoot
  absolutes <- mapM normalizeForCompare (nub (junctionLibs ++ siblings))
  let entries = "." : nub [toPosixPath (relativePathFrom base p) | p <- absolutes, p /= base]
  RW.writeFileTextAs (packageRoot </> "cabal.project") (unlines ("packages:" : map ("  " ++) entries))

toPosixPath :: FilePath -> FilePath
toPosixPath = map (\c -> if c == '\\' then '/' else c)

renderDeployScript :: FilePath -> FilePath -> FilePath -> [String] -> String -> String
renderDeployScript collectionRoot packageRoot destination exes tier =
  unlines
    ( [ "@echo off",
        "rem Generated bootstrap deploy: rebuild this package into the " ++ tier ++ " tier.",
        "rem Driven by the layer below and by raw cabal, so it never depends on the",
        "rem tool it rebuilds. Do not hand edit; regenerate the gadget lifecycle.",
        "setlocal",
        "for %%I in (\"%~dp0" ++ upDirs packageDepth ++ "\") do set \"MACHINE_GIZMOS=%%~fI\"",
        "cd /d \"%MACHINE_GIZMOS%\" || exit /b 1",
        "set \"PACKAGE=" ++ packageRel ++ "\"",
        "if exist \"%PACKAGE%\\bin\" rmdir /s /q \"%PACKAGE%\\bin\"",
        "pushd \"%PACKAGE%\" || exit /b 1",
        "cabal install all:exes --project-file=cabal.project --installdir=bin --install-method=copy --overwrite-policy=always",
        "set \"RC=%ERRORLEVEL%\"",
        "popd",
        "if not \"%RC%\"==\"0\" exit /b %RC%",
        "if not exist \"" ++ destinationRel ++ "\" mkdir \"" ++ destinationRel ++ "\""
      ]
        ++ [ "copy /Y \"%PACKAGE%\\bin\\" ++ exe ++ ".exe\" \"" ++ destinationRel ++ "\\" ++ exe ++ ".exe\" >nul"
           | exe <- exes
           ]
        ++ ["exit /b %ERRORLEVEL%"]
    )
  where
    packageRel = makeRelative collectionRoot packageRoot
    destinationRel = makeRelative collectionRoot destination
    packageDepth = length (splitDirectories packageRel)

upDirs :: Int -> String
upDirs n = intercalate "\\" (replicate n "..")

registerGadget :: FilePath -> String -> IO String
registerGadget file gadgetName = do
  validateSimpleName "gadget" gadgetName
  target <- load file
  let gizmoDir = gizmoRoot target
      wiresRoot = gizmoDir </> gadgetName ++ ".wires"
  when (M.member (GadgetName gadgetName) (gizmoGadgets target)) $
    fail ("gizmo already declares a gadget named " ++ gadgetName)
  present <- doesDirectoryExist wiresRoot
  unless present (fail ("no wires root to register: " ++ wiresRoot))
  cabalRel <- inferGadgetCabalProject wiresRoot gadgetName
  packageRoots <- inferEstablishPackageRoots wiresRoot
  exes <- concat <$> mapM packageExecutables packageRoots
  ensureStandardButtonPlans packageRoots
  createDirectoryIfMissing True (wiresRoot </> "bin")
  machineImport <- machineImportPrefix file target
  appendFile file $
    unlines
      ( ""
          : "# registered from wires root already in place"
          : renderEstablishedGadgetLines machineImport gadgetName wiresRoot cabalRel packageRoots exes
      )
  registered <- load file
  gadget <- either fail pure (lookupGadget (GadgetName gadgetName) registered)
  absWires <- regenerateGadgetLifecycle registered gadget gadgetName file wiresRoot False
  checkResult <- load file >>= checkGizmo
  collectionResult <- checkCollectionIntegrity file
  pure $
    unlines
      [ "registered gadget: " ++ gadgetName,
        "  wires root: " ++ absWires,
        "  cabal: " ++ cabalRel,
        "  packages: " ++ show (map takeFileName packageRoots),
        trimLine checkResult,
        trimLine collectionResult
      ]

createGadgetFromWires :: FilePath -> FilePath -> String -> IO String
createGadgetFromWires file sourceWires gadgetName = do
  validateSimpleName "gadget" gadgetName
  target <- load file
  let targetGizmoDir = gizmoRoot target
      wiresRoot = targetGizmoDir </> gadgetName ++ ".wires"
  when (M.member (GadgetName gadgetName) (gizmoGadgets target)) $
    fail ("target gizmo already has a gadget named " ++ gadgetName)
  targetExists <- doesDirectoryExist wiresRoot
  when targetExists (fail ("target already contains a gadget folder: " ++ wiresRoot))
  sourceRoot <- resolveExistingWiresRoot sourceWires
  copyDirectoryExcluding generatedLifecycleNames sourceRoot wiresRoot
  cabalRel <- inferGadgetCabalProject wiresRoot gadgetName
  packageRoots <- inferEstablishPackageRoots wiresRoot
  exes <- concat <$> mapM packageExecutables packageRoots
  ensureStandardButtonPlans packageRoots
  createDirectoryIfMissing True (wiresRoot </> "bin")
  machineImport <- machineImportPrefix file target
  appendFile file $
    unlines
      ( ""
          : "# established from wires root"
          : renderEstablishedGadgetLines machineImport gadgetName wiresRoot cabalRel packageRoots exes
      )
  established <- load file
  gadget <- either fail pure (lookupGadget (GadgetName gadgetName) established)
  _ <- writeEffectiveCabalFor file gadgetName
  absWires <- regenerateGadgetLifecycle established gadget gadgetName file wiresRoot False
  runGrantedProgram established gadget (GadgetName gadgetName) "buttons" [absWires </> ".build" </> "build.buttons"]
  runGrantedProgram established gadget (GadgetName gadgetName) "buttons" [absWires </> ".install" </> "install.buttons"]
  check <- load file >>= checkGizmo
  pure $
    unlines
      [ "created gadget from wires: " ++ gadgetName,
        "source-wires: " ++ sourceRoot,
        "authority: " ++ file,
        "wires-root: " ++ wiresRoot,
        "package roots: " ++ unwords (map (makeRelative wiresRoot) packageRoots),
        "phase sequences validated under: " ++ absWires,
        trimLine check
      ]

generatedLifecycleNames :: [String]
generatedLifecycleNames =
  [ "dist-newstyle",
    ".build",
    ".install",
    ".test",
    ".document",
    ".wires-verification",
    ".buttons",
    ".onepush",
    "bin"
  ]

resolveExistingWiresRoot :: FilePath -> IO FilePath
resolveExistingWiresRoot requested = do
  root <- makeAbsolute requested
  exists <- doesDirectoryExist root
  unless exists (fail ("source wires root is not a directory: " ++ requested))
  unless (".wires" `isSuffixOf` takeFileName (dropTrailingPathSeparator root)) $
    fail ("source must be a .wires folder: " ++ requested)
  canonicalizePath root

inferGadgetCabalProject :: FilePath -> String -> IO FilePath
inferGadgetCabalProject wiresRoot gadgetName = do
  let projectCabal = wiresRoot </> "projects" </> "cabal.project"
      rootCabal = wiresRoot </> "cabal.project"
  hasProject <- doesFileExist projectCabal
  hasRoot <- doesFileExist rootCabal
  case (hasProject, hasRoot) of
    (True, _) -> pure (takeFileName wiresRoot </> "projects" </> "cabal.project")
    (False, True) -> pure (takeFileName wiresRoot </> "cabal.project")
    _ -> fail ("cannot infer cabal.project for " ++ gadgetName ++ "; expected projects/cabal.project or cabal.project under " ++ wiresRoot)

inferEstablishPackageRoots :: FilePath -> IO [FilePath]
inferEstablishPackageRoots wiresRoot = do
  declared <- readWireProjectPackageRoots wiresRoot
  if not (null declared)
    then pure declared
    else do
      discovered <- discoverPackageMarkerRoots wiresRoot
      let nested = filter (isNestedPackageRoot wiresRoot) discovered
          fallback = if null nested then filter (/= wiresRoot) discovered else nested
      case fallback of
        [] -> fail ("cannot infer package roots under " ++ wiresRoot)
        roots -> pure roots

readWireProjectPackageRoots :: FilePath -> IO [FilePath]
readWireProjectPackageRoots wiresRoot = do
  let wireProject = wiresRoot </> "projects" </> "wire.project"
  exists <- doesFileExist wireProject
  if not exists
    then pure []
    else do
      text <- readFile' wireProject
      pure [wiresRoot </> "projects" </> normalise rel | rel <- parseIndentedSection "packages:" text]

parseIndentedSection :: String -> String -> [String]
parseIndentedSection header text =
  go False (lines text)
  where
    go _ [] = []
    go active (line : rest)
      | trimWhitespace line == header = go True rest
      | active && ":" `isSuffixOf` trimWhitespace line = []
      | active =
          let value = trimWhitespace line
           in if null value || "#" `isPrefixOf` value
                then go active rest
                else value : go active rest
      | otherwise = go active rest

discoverPackageMarkerRoots :: FilePath -> IO [FilePath]
discoverPackageMarkerRoots root = do
  entries <- listDirectory root
  childRoots <- fmap concat $
    forM entries $ \entry ->
      if entry `elem` generatedLifecycleNames
        then pure []
        else do
          let path = root </> entry
          isDir <- doesDirectoryExist path
          if isDir
            then discoverPackageMarkerRoots path
            else pure []
  marker <- isPackageMarkerRoot root
  pure (if marker then root : childRoots else childRoots)

isPackageMarkerRoot :: FilePath -> IO Bool
isPackageMarkerRoot dir = do
  descriptor <- anyM doesFileExist [dir </> "package.nut", dir </> "package.garrage", dir </> "package.bolt", dir </> "package.cog"]
  cabals <- findImmediateExtensionFiles dir ".cabal"
  pure (descriptor || not (null cabals))

findImmediateExtensionFiles :: FilePath -> String -> IO [FilePath]
findImmediateExtensionFiles dir ext = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      entries <- listDirectory dir
      filterM doesFileExist [dir </> entry | entry <- entries, takeExtension entry == ext]

isNestedPackageRoot :: FilePath -> FilePath -> Bool
isNestedPackageRoot wiresRoot packageRoot =
  case splitDirectories (normalise (makeRelative wiresRoot packageRoot)) of
    "projects" : _ : "src" : _ -> True
    _ -> False

ensureStandardButtonPlans :: [FilePath] -> IO ()
ensureStandardButtonPlans packageRoots =
  forM_ packageRoots $ \packageRoot -> do
    ok <- isPackageMarkerRoot packageRoot
    unless ok (fail ("refusing to scaffold buttons.plan in ambiguous package root: " ++ packageRoot))
    let planPath = packageRoot </> "buttons.plan"
    exists <- doesFileExist planPath
    unless exists (writeFile planPath standardButtonsPlan)

standardButtonsPlan :: String
standardButtonsPlan =
  unlines
    [ "sequence make",
      "button 01-prepare-verification.button --prepare-verification",
      "button 02-check.button --check",
      "button 03-object-check.button --object-check",
      "button 04-compile-wires.button --compile-wires",
      "button 05-cast.button --cast",
      "include install",
      "include test",
      "include documentation",
      "button 09-record-verification.button --record-verification",
      "",
      "sequence install",
      "button install-01-halt-project-bin.button --halt-project-bin",
      "button install-02-clean-project-bin.button --clean-project-bin",
      "button install-03-cabal-install.button --cabal-install",
      "button install-04-record-install.button --record-install",
      "",
      "sequence test",
      "button test-01-test.button --test",
      "button test-02-record-test.button --record-test",
      "",
      "sequence documentation",
      "button documentation-01-haddock.button --haddock",
      "button documentation-02-codfish.button --codfish",
      "button documentation-03-record-documentation.button --record-documentation"
    ]

renderEstablishedGizmoAuthority :: String -> String -> FilePath -> FilePath -> [FilePath] -> IO String
renderEstablishedGizmoAuthority gizmoName gadgetName wiresRoot cabalRel packageRoots = do
  exes <- concat <$> mapM packageExecutables packageRoots
  pure $
    unlines $
      [ "gizmo " ++ gizmoName,
        "",
        "use-gizmo machine path=../machine.gizmo/machine.gadgets",
        ""
      ]
        ++ renderEstablishedGadgetLines "machine:" gadgetName wiresRoot cabalRel packageRoots exes

-- | Authority lines for a gadget being established.
--
-- expose-bin is emitted per executable the gadget's packages actually declare.
-- Emitting it unconditionally gave library-only gadgets a program that does not
-- exist; omitting it entirely left gadgets that do ship one unable to have it
-- resolved, so a tool could be built and installed and still be unreachable.
renderEstablishedGadgetLines :: String -> String -> FilePath -> FilePath -> [FilePath] -> [String] -> [String]
renderEstablishedGadgetLines machinePrefix gadgetName wiresRoot cabalRel packageRoots exes =
  let rootName = takeFileName wiresRoot
      packageLines =
        [ "expose-lib " ++ gadgetName ++ " " ++ packageNameFromRoot packageRoot ++ " path=" ++ (rootName </> makeRelative wiresRoot packageRoot)
        | packageRoot <- packageRoots
        ]
      binLines =
        [ "expose-bin " ++ gadgetName ++ " " ++ exe ++ " path=" ++ (rootName </> "bin")
        | exe <- nub exes
        ]
   in [ "gadget " ++ gadgetName ++ " root=" ++ rootName ++ " cabal=" ++ cabalRel
      ]
        ++ packageLines
        ++ binLines
        ++ [ "junction " ++ gadgetName ++ " " ++ machinePrefix ++ "self libs=folders bins=buttons,wires,garrage,gofur,codfish",
             "junction " ++ gadgetName ++ " " ++ machinePrefix ++ "gizmos-and-gadgets bins=operations-hs,gizmo-runtime,merlin"
           ]

packageNameFromRoot :: FilePath -> String
packageNameFromRoot = takeFileName . dropTrailingPathSeparator

machineImportPrefix :: FilePath -> Gizmo -> IO String
machineImportPrefix file target
  | unGizmoName (gizmoName target) == "machine" = pure ""
  | otherwise = do
      targetAuthCanon <- canonicalizePath file
      let machineAuth = takeDirectory (gizmoRoot target) </> ".." </> "machine.gizmo" </> "machine.gadgets"
      machineCanon <- canonicalizePath machineAuth
      matches <- filterM (\(_, p) -> importsAuthority machineCanon p) (M.toList (gizmoImports target))
      case matches of
        (alias, _) : _ -> pure (alias ++ ":")
        [] ->
          fail
            ( "target authority does not import machine.gizmo; cannot infer lifecycle tool junctions from "
                ++ targetAuthCanon
            )

anyM :: Monad m => (a -> m Bool) -> [a] -> m Bool
anyM predicate =
  foldM
    (\found value ->
       if found
         then pure True
         else predicate value)
    False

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
  absWires <- canonicalizePath =<< makeAbsolute (gadgetRoot gd)
  current <- lifecycleFingerprintCurrent g gd file absWires
  if current
    then do
      validatePhaseSequences absWires False
      pure ("gadget lifecycle current: " ++ gadget ++ "\n  wires root: " ++ absWires ++ "\n")
    else do
      refreshed <- regenerateGadgetLifecycle g gd gadget file absWires False
      writeLifecycleFingerprint file gadget refreshed
      pure ("refreshed gadget lifecycle: " ++ gadget ++ "\n  wires root: " ++ refreshed ++ "\n")

-- | The lifecycle generators are repair operations, not freshness checks. Their
-- output depends on the authority, package declarations, button definitions and
-- the generator binaries. Persisting that exact input/output surface lets an
-- unchanged onepush prove it is current without launching three nested tools.
lifecycleFingerprintPath :: FilePath -> FilePath
lifecycleFingerprintPath root = root </> ".wires-verification" </> "lifecycle.fingerprint"

lifecycleFingerprintCurrent :: Gizmo -> Gadget -> FilePath -> FilePath -> IO Bool
lifecycleFingerprintCurrent g gadget auth root = do
  let stamp = lifecycleFingerprintPath root
  exists <- doesFileExist stamp
  if not exists
    then pure False
    else do
      recorded <- readFile' stamp
      expected <- lifecycleFingerprintContent g gadget auth root
      pure (recorded == expected)

writeLifecycleFingerprint :: FilePath -> String -> FilePath -> IO ()
writeLifecycleFingerprint auth gadgetName root = do
  g <- load auth
  gadget <- either fail pure (lookupGadget (GadgetName gadgetName) g)
  content <- lifecycleFingerprintContent g gadget auth root
  let stamp = lifecycleFingerprintPath root
  createDirectoryIfMissing True (takeDirectory stamp)
  writeFile stamp content

lifecycleFingerprintContent :: Gizmo -> Gadget -> FilePath -> FilePath -> IO String
lifecycleFingerprintContent g gadget auth root = do
  authority <- readFile' auth
  files <- lifecycleFingerprintFiles root
  fileEntries <- forM files $ \path -> do
    content <- readFile' path
    pure (show (makeRelative root path, content))
  tools <- mapM (lifecycleToolIdentity g gadget) ["garrage", "gofur", "wires"]
  pure (unlines ([show ("authority", authority)] ++ map show tools ++ fileEntries))

lifecycleToolIdentity :: Gizmo -> Gadget -> String -> IO (String, FilePath, Integer, String)
lifecycleToolIdentity g gadget name = do
  resolution <- resolveProgram g (gadgetName gadget) (ExeName name) >>= either fail pure
  path <- makeAbsolute (resolvedPath resolution)
  size <- getFileSize path
  modified <- getModificationTime path
  pure (name, normalise path, size, show modified)

lifecycleFingerprintFiles :: FilePath -> IO [FilePath]
lifecycleFingerprintFiles root = sort <$> walk root
  where
    walk dir = do
      entries <- sort <$> listDirectory dir
      fmap concat $ forM entries $ \entry -> do
        let path = dir </> entry
        isDir <- doesDirectoryExist path
        if isDir
          then if entry `elem` lifecycleFingerprintExcludedDirectories then pure [] else walk path
          else pure [path | lifecycleFingerprintFile entry]

lifecycleFingerprintExcludedDirectories :: [FilePath]
lifecycleFingerprintExcludedDirectories =
  [".git", ".wires-verification", "bin", "dist-newstyle"]

lifecycleFingerprintFile :: FilePath -> Bool
lifecycleFingerprintFile name =
  takeExtension name `elem` [".button", ".buttons", ".cabal", ".garrage", ".nut", ".project"]
    || name
      `elem` [ "onepush.bat",
               "onepush.sh",
               "uninstaller.bat",
               "uninstaller.sh",
               "deploy-to-top.bat",
               "deploy-to-projects.bat"
             ]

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
        trimLine refreshed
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
  preserved <- if hadConfig then Just <$> readFile' destConfig else pure Nothing
  removePathForcibly destMachine
  copyDirectoryExcluding ["dist-newstyle"] sourceMachine destMachine
  case preserved of
    Just text -> writeFile destConfig text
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
  sourceText <- readFile' sourceAuthority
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
        trimLine check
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

moveIfExists :: FilePath -> FilePath -> IO ()
moveIfExists src dst = do
  exists <- doesFileExist src
  when exists (renamePath src dst)

-- Ship-style clean: strip build artifacts (every dist-newstyle and bin directory)
-- from a gizmo's gadgets so the tree is source-only. After this, the gizmo must be
-- rebuilt with installer.sh / installer.bat. Best-effort: a locked artifact (e.g. a
-- running exe's dir) is reported, not fatal.
cleanGizmo :: FilePath -> IO String
cleanGizmo file = do
  g <- load file
  reports <- concat <$> mapM cleanRoot (map gadgetRoot (M.elems (gizmoGadgets g)))
  pure (renderClean ("gizmo " ++ unGizmoName (gizmoName g)) reports)

cleanGadget :: FilePath -> String -> IO String
cleanGadget file gadget = do
  g <- load file
  gd <- either fail pure (lookupGadget (GadgetName gadget) g)
  reports <- cleanRoot (gadgetRoot gd)
  pure (renderClean ("gadget " ++ gadget) reports)

renderClean :: String -> [String] -> String
renderClean label reports =
  unlines $
    ("cleaned " ++ label ++ ":")
      : (if null reports then ["  (nothing to remove)"] else map ("  removed: " ++) reports)

cleanRoot :: FilePath -> IO [String]
cleanRoot root = do
  dirs <- findArtifactDirs root
  dirReports <- mapM removeReport dirs
  files <- findArtifactFiles root
  fileReports <- mapM removeFileReport files
  pure (dirReports ++ fileReports)

artifactDirNames :: [String]
artifactDirNames =
  [ "dist-newstyle",
    ".wires-cabal",
    ".build",
    ".install",
    ".test",
    ".document",
    ".wires-verification",
    ".buttons",
    ".onepush",
    ".onepush-bootstrap",
    "bin",
    "mailbox",
    ".gremlins-evaluation"
  ]

artifactFileNames :: [String]
artifactFileNames =
  [ "documentation.stamp",
    "cabal.project.local",
    "cabal-raw.log"
  ]

artifactFileExtensions :: [String]
artifactFileExtensions =
  [ ".exe",
    ".o",
    ".hi",
    ".dyn_o",
    ".dyn_hi",
    ".dll",
    ".so",
    ".a",
    ".prof",
    ".tix",
    ".log",
    ".tmp",
    ".part"
  ]

-- Recursively find generated artifact directories without descending into them
-- once found.
findArtifactDirs :: FilePath -> IO [FilePath]
findArtifactDirs root = do
  entries <- listDirectorySafe root
  fmap concat $
    forM entries $ \e -> do
      let p = root </> e
      isDir <- doesDirectoryExist p
      if not isDir
        then pure []
        else
          if e `elem` artifactDirNames
            then pure [p]
            else findArtifactDirs p

findArtifactFiles :: FilePath -> IO [FilePath]
findArtifactFiles root = do
  entries <- listDirectorySafe root
  fmap concat $
    forM entries $ \e -> do
      let p = root </> e
      isDir <- doesDirectoryExist p
      isFile <- doesFileExist p
      if isDir
        then
          if e `elem` artifactDirNames
            then pure []
            else findArtifactFiles p
        else
          pure [p | isFile && isArtifactFile e]

isArtifactFile :: FilePath -> Bool
isArtifactFile name =
  name `elem` artifactFileNames || takeExtension name `elem` artifactFileExtensions || ".exe.parked" `isSuffixOf` name

removeReport :: FilePath -> IO String
removeReport path = do
  outcome <- try (removePathForcibly path) :: IO (Either SomeException ())
  pure $ case outcome of
    Right () -> path
    Left err -> path ++ " (FAILED: " ++ show err ++ ")"

removeFileReport :: FilePath -> IO String
removeFileReport path = do
  outcome <- try (removeFile path) :: IO (Either SomeException ())
  pure $ case outcome of
    Right () -> path
    Left err -> path ++ " (FAILED: " ++ show err ++ ")"

-- The inverse of clean: rebuild each gadget's artifacts. A gadget that carries an
-- installer script (only self does -- it is the toolchain bootstrap, pure cabal
-- needing no pre-built tools) installs via that installer; every other gadget
-- rebuilds via onepush --install-only using the now-available junctioned tools.
-- Gadgets install in provider-first order.
installGizmo :: FilePath -> IO String
installGizmo file = do
  g <- load file
  reports <- forM (installOrder g) (installOne file g)
  pure (unlines (("installed gizmo " ++ unGizmoName (gizmoName g) ++ ":") : reports))

installGadget :: FilePath -> String -> IO String
installGadget file gadget = do
  g <- load file
  _ <- either fail pure (lookupGadget (GadgetName gadget) g)
  report <- installOne file g (GadgetName gadget)
  pure (unlines ["installed gadget " ++ gadget ++ ":", report])

installOne :: FilePath -> Gizmo -> GadgetName -> IO String
installOne file g n = do
  gd <- either fail pure (lookupGadget n g)
  located <- locateEndpoint "installer" gd
  let hasInstaller = case located of
        Right loc -> onepushResolved loc /= Nothing
        Left _ -> False
  if hasInstaller
    then runGadgetEndpoint "installer" file name [] >> pure ("  " ++ name ++ " [installer]")
    else
      runGadgetEndpointWithButtons file name ["--install-only"]
        >> pure ("  " ++ name ++ " [onepush --install-only]")
  where
    name = unGadgetName n

-- Walk gadgets in provider-first order, check install freshness, and rebuild any
-- stale or missing exposed bins through the gate (junctioned onepush/installer ?
-- not raw .bat invocation).
refreshAll :: FilePath -> IO String
refreshAll file = do
  g <- load file
  reports <- forM (installOrder g) (refreshOneGadget file g)
  pure $
    unlines
      ( ("refresh-all " ++ file ++ " (via gate onepush; bats are not run standalone):") : reports)

refreshCollection :: FilePath -> IO String
refreshCollection file = do
  seed <- load file
  let gizmosRoot = takeDirectory (gizmoRoot seed)
  entries <- listDirectory gizmosRoot
  let gizmoDirs = filter (".gizmo" `isSuffixOf`) entries
  auths <-
    filterM
      doesFileExist
      [ gizmosRoot </> d </> (name ++ ".gadgets") | d <- gizmoDirs, let name = maybe d id (stripSuffix ".gizmo" d)
      ]
  reports <- mapM refreshAll auths
  pure $
    unlines
      ( ("refresh-collection under " ++ gizmosRoot ++ ":") : reports)

refreshOneGadget :: FilePath -> Gizmo -> GadgetName -> IO String
refreshOneGadget file g n = do
  gd <- either fail pure (lookupGadget n g)
  let name = unGadgetName n
  before <- checkInstallFreshness g gd
  if not (freshnessNeedsRefresh before)
    then
      pure $
        unlines
          [ "  " ++ name ++ ": fresh (skipped)",
            indentReport (renderInstallFreshness before)
          ]
    else do
      removeStaleArtifacts before
      _ <- installOne file g n
      after <- checkInstallFreshness g gd
      if freshnessNeedsRefresh after
        then
          fail $
            unlines
              [ "refresh failed for " ++ name ++ ": artefacts still stale or missing after gate onepush",
                indentReport (renderInstallFreshness after)
              ]
        else
          pure $
            unlines
              [ "  " ++ name ++ ": refreshed",
                indentReport (renderInstallFreshness after)
              ]

indentReport :: String -> String
indentReport = unlines . map ("    " ++) . lines

-- Order gadgets so a gadget installs only after its local junction providers do.
installOrder :: Gizmo -> [GadgetName]
installOrder g = go [] (M.keys (gizmoGadgets g))
  where
    localNames = M.keys (gizmoGadgets g)
    providersOf n = [p | j <- gizmoJunctions g, junctionConsumer j == n, let p = junctionProvider j, p `elem` localNames]
    go placed [] = reverse placed
    go placed remaining = case filter (\n -> all (`elem` placed) (providersOf n)) remaining of
      [] -> reverse placed ++ remaining
      (ready : _) -> go (ready : placed) (filter (/= ready) remaining)

-- Regenerate a gadget's effective cabal.project against an authority: keeps the
-- gadget's owned packages and re-adds each junctioned provider package with the
-- correct relative (../) path computed from the gadget's current location. Used
-- after a gadget moves between gizmos so cross-gizmo deps resolve at the new home.
writeEffectiveCabalFor :: FilePath -> String -> IO String
writeEffectiveCabalFor file gadget = do
  plan <- loadPlan file gadget
  let out = gadgetCabalProject (planConsumer plan)
  rendered <- renderRewrittenEffectiveCabal out plan
  createDirectoryIfMissing True (takeDirectory out)
  writeFile out rendered
  pure ("wrote " ++ out ++ "\n")

-- Split a single gadget out of the operating gizmo into its own new gizmo -- the
-- inverse of folding it in. Merge provenance (division comments) is used to
-- validate that this split restores a known pre-merge configuration. The gadget's
-- intra-gizmo junctions become cross-gizmo (qualified with the source gizmo name,
-- plus a use-gizmo import), its lines are removed from the source authority, and
-- its buttons/onepush regenerate at the new home. Reverse junctions (another gadget
-- junctioning TO this one) are not handled; the split gadget is expected to be a
-- consumer, not a provider.
renameGizmo :: FilePath -> String -> IO String
renameGizmo file newName = do
  source <- load file
  validateSimpleName "gizmo" newName
  let oldName = unGizmoName (gizmoName source)
      oldRoot = gizmoRoot source
      collectionRoot = takeDirectory oldRoot
      newRoot = collectionRoot </> newName ++ ".gizmo"
      oldAuthority = file
      newAuthority = newRoot </> newName ++ ".gadgets"
  when (oldName == newName) (fail "rename-gizmo requires a different name")
  exists <- doesPathExist newRoot
  when exists (fail ("rename-gizmo target already exists: " ++ newRoot))
  authorities <- collectionAuthorityFiles collectionRoot
  let touchedRoots = nub (oldRoot : newRoot : map takeDirectory authorities)
  withGizmoTransaction ("rename-gizmo-" ++ oldName ++ "-" ++ newName) touchedRoots $ do
    renamePath oldRoot newRoot
    renamePath
      (newRoot </> oldName ++ ".gadgets")
      newAuthority
    forM_ authorities $ \authority -> do
      let actual =
            if normalise authority == normalise oldAuthority
              then newAuthority
              else authority
      raw <- readFile' actual
      writeFile actual (renameGizmoAuthority oldName newName raw)
    moveIfExists
      (newRoot </> oldName ++ ".bat")
      (newRoot </> newName ++ ".bat")
    moveIfExists
      (newRoot </> oldName ++ ".config")
      (newRoot </> newName ++ ".config")
    checkResult <- load newAuthority >>= checkGizmo
    collectionResult <- checkCollectionIntegrity newAuthority
    pure $
      unlines
        [ "renamed gizmo " ++ oldName ++ " -> " ++ newName,
          "  root: " ++ oldRoot ++ " -> " ++ newRoot,
          trimLine checkResult,
          trimLine collectionResult
        ]

renameGadget :: FilePath -> String -> String -> IO String
renameGadget file oldName newName = do
  source <- load file
  validateSimpleName "gadget" oldName
  validateSimpleName "gadget" newName
  when (oldName == newName) (fail "rename-gadget requires a different name")
  oldGadget <- either fail pure (lookupGadget (GadgetName oldName) source)
  when (M.member (GadgetName newName) (gizmoGadgets source)) $
    fail ("rename-gadget target already exists: " ++ newName)
  let sourceGizmo = unGizmoName (gizmoName source)
      oldRoot = gadgetRoot oldGadget
      newRoot = takeDirectory oldRoot </> newName ++ ".wires"
      collectionRoot = takeDirectory (gizmoRoot source)
  exists <- doesPathExist newRoot
  when exists (fail ("rename-gadget target root already exists: " ++ newRoot))
  authorities <- collectionAuthorityFiles collectionRoot
  let touchedRoots = nub (map takeDirectory authorities)
  withGizmoTransaction ("rename-gadget-" ++ oldName ++ "-" ++ newName) touchedRoots $ do
    renamePath oldRoot newRoot
    renameRootStageDescriptor newRoot oldName newName
    moveIfExists
      (gizmoRoot source </> oldName ++ ".bat")
      (gizmoRoot source </> newName ++ ".bat")
    moveIfExists
      (gizmoRoot source </> oldName ++ ".config")
      (gizmoRoot source </> newName ++ ".config")
    forM_ authorities $ \authority -> do
      raw <- readFile' authority
      writeFile authority (renameGadgetAuthority sourceGizmo oldName newName raw)
    _ <- writeEffectiveCabalFor file newName
    checkResult <- load file >>= checkGizmo
    collectionResult <- checkCollectionIntegrity file
    pure $
      unlines
        [ "renamed gadget " ++ sourceGizmo ++ ":" ++ oldName ++ " -> " ++ sourceGizmo ++ ":" ++ newName,
          "  root: " ++ oldRoot ++ " -> " ++ newRoot,
          trimLine checkResult,
          trimLine collectionResult
        ]

renamePackage :: FilePath -> String -> String -> String -> IO String
renamePackage file gadgetName oldName newName = do
  source <- load file
  validateSimpleName "gadget" gadgetName
  validateSimpleName "package" oldName
  validateSimpleName "package" newName
  when (oldName == newName) (fail "rename-package requires a different name")
  gadget <- either fail pure (lookupGadget (GadgetName gadgetName) source)
  let root = gadgetRoot gadget
      projectsRoot = root </> "projects"
      oldRoot = projectsRoot </> oldName
      newRoot = projectsRoot </> newName
  oldExists <- doesDirectoryExist oldRoot
  unless oldExists (fail ("rename-package source does not exist: " ++ oldRoot))
  newExists <- doesPathExist newRoot
  when newExists (fail ("rename-package target already exists: " ++ newRoot))
  withGizmoTransaction ("rename-package-" ++ oldName ++ "-" ++ newName) [gizmoRoot source] $ do
    renamePath oldRoot newRoot
    renamePackageCabalFile newRoot oldName newName
    descriptorFiles <- packageDescriptorFiles root
    forM_ descriptorFiles $ \descriptor -> do
      raw <- readFile' descriptor
      writeFile descriptor (renamePackageDescriptor oldName newName raw)
    _ <- writeEffectiveCabalFor file gadgetName
    checkResult <- load file >>= checkGizmo
    collectionResult <- checkCollectionIntegrity file
    pure $
      unlines
        [ "renamed package " ++ oldName ++ " -> " ++ newName,
          "  gadget: " ++ unGizmoName (gizmoName source) ++ ":" ++ gadgetName,
          "  root: " ++ oldRoot ++ " -> " ++ newRoot,
          trimLine checkResult,
          trimLine collectionResult
        ]

-- | Move a package from one gadget's projects folder into another's.
--
-- Packages may move freely between gadgets, which is a project-folder level
-- rearrangement. They may not move between gizmos that are not junctioned --
-- that boundary is what an unjunctioned gizmo exists to assert, and this is the
-- only layer that can see the junction graph to enforce it. Both authorities are
-- rewritten and both lifecycles regenerated inside one transaction, so a failure
-- cannot leave the package owned by neither gadget.
movePackage :: FilePath -> String -> String -> String -> IO String
movePackage file packageName fromGadget toGadget = do
  source <- load file
  validateSimpleName "gadget" fromGadget
  validateSimpleName "gadget" toGadget
  validateSimpleName "package" packageName
  when (fromGadget == toGadget) (fail "move-package requires a different destination gadget")
  from <- either fail pure (lookupGadget (GadgetName fromGadget) source)
  to <- either fail pure (lookupGadget (GadgetName toGadget) source)
  let oldRoot = gadgetRoot from </> "projects" </> packageName
      newRoot = gadgetRoot to </> "projects" </> packageName
  oldExists <- doesDirectoryExist oldRoot
  unless oldExists (fail ("move-package source does not exist: " ++ oldRoot))
  newExists <- doesPathExist newRoot
  when newExists (fail ("move-package target already exists: " ++ newRoot))
  -- The destination must be reachable from the moving gadget. Without this a
  -- package could be dropped into a gizmo that never declared a relationship.
  fromContext <- loadContext file fromGadget
  case Context.guardReachablePath fromContext (gadgetRoot to) of
    Left e -> fail ("move-package refused: " ++ e)
    Right _ -> pure ()
  withGizmoTransaction ("move-package-" ++ packageName) [gizmoRoot source] $ do
    renamePath oldRoot newRoot
    _ <- writeEffectiveCabalFor file fromGadget
    _ <- writeEffectiveCabalFor file toGadget
    reloaded <- load file
    fromGadget' <- either fail pure (lookupGadget (GadgetName fromGadget) reloaded)
    toGadget' <- either fail pure (lookupGadget (GadgetName toGadget) reloaded)
    _ <- regenerateGadgetLifecycle reloaded fromGadget' fromGadget file (gadgetRoot fromGadget') False
    _ <- regenerateGadgetLifecycle reloaded toGadget' toGadget file (gadgetRoot toGadget') False
    checkResult <- load file >>= checkGizmo
    collectionResult <- checkCollectionIntegrity file
    pure $
      unlines
        [ "moved package " ++ packageName,
          "  from: " ++ fromGadget ++ " (" ++ oldRoot ++ ")",
          "  into: " ++ toGadget ++ " (" ++ newRoot ++ ")",
          "  note: expose-lib entries for " ++ packageName ++ " must name the new gadget",
          trimLine checkResult,
          trimLine collectionResult
        ]

collectionAuthorityFiles :: FilePath -> IO [FilePath]
collectionAuthorityFiles collectionRoot = do
  entries <- sort <$> listDirectory collectionRoot
  filterM doesFileExist (mapMaybe (collectionAuthorityPath collectionRoot) entries)

renameGizmoAuthority :: String -> String -> String -> String
renameGizmoAuthority oldName newName =
  unlines . map renameLine . lines
  where
    renameLine raw =
      case words (takeWhile (/= '#') raw) of
        ["gizmo", declared]
          | declared == oldName -> preserveComment raw ("gizmo " ++ newName)
        ("use-gizmo" : alias : rest)
          | alias == oldName ->
              preserveComment raw
                (unwords ("use-gizmo" : newName : map renamePathToken rest))
        ("junction" : consumer : provider : rest) ->
          preserveComment raw
            (unwords ("junction" : consumer : renameProvider provider : rest))
        _ -> raw
    renamePathToken token =
      replaceText
        (oldName ++ ".gizmo/" ++ oldName ++ ".gadgets")
        (newName ++ ".gizmo/" ++ newName ++ ".gadgets")
        ( replaceText
            (oldName ++ ".gizmo\\" ++ oldName ++ ".gadgets")
            (newName ++ ".gizmo\\" ++ newName ++ ".gadgets")
            token
        )
    renameProvider provider =
      case break (== ':') provider of
        (alias, ':' : name)
          | alias == oldName -> newName ++ ":" ++ name
        _ -> provider

renameGadgetAuthority :: String -> String -> String -> String -> String
renameGadgetAuthority gizmo oldName newName =
  unlines . map renameLine . lines
  where
    renameLine raw =
      case words (takeWhile (/= '#') raw) of
        ("gadget" : name : rest)
          | name == oldName ->
              preserveComment raw
                (unwords ("gadget" : newName : map renameRootToken rest))
        ("expose-lib" : name : rest)
          | name == oldName ->
              preserveComment raw
                (unwords ("expose-lib" : newName : map renameRootToken rest))
        ("expose-bin" : name : rest)
          | name == oldName ->
              preserveComment raw
                (unwords ("expose-bin" : newName : map renameRootToken rest))
        ("junction" : consumer : provider : rest) ->
          preserveComment raw
            ( unwords
                ( "junction"
                    : renameConsumer consumer
                    : renameProvider provider
                    : map renameRootToken rest
                )
            )
        _ -> raw
    renameConsumer value
      | value == oldName = newName
      | otherwise = value
    renameProvider value
      | value == oldName = newName
      | value == gizmo ++ ":" ++ oldName = gizmo ++ ":" ++ newName
      | otherwise = value
    renameRootToken =
      replaceText
        (oldName ++ ".wires")
        (newName ++ ".wires")

renameRootStageDescriptor :: FilePath -> String -> String -> IO ()
renameRootStageDescriptor root oldName newName = do
  let oldDescriptor = root </> oldName ++ ".wire"
      newDescriptor = root </> newName ++ ".wire"
  oldExists <- doesFileExist oldDescriptor
  newExists <- doesFileExist newDescriptor
  when newExists (fail ("rename-gadget target descriptor already exists: " ++ newDescriptor))
  when oldExists $ do
    raw <- readFile' oldDescriptor
    writeFile oldDescriptor (renameStageName oldName newName raw)
    renamePath oldDescriptor newDescriptor
  descriptors <- filter ((== ".wire") . takeExtension) <$> listDirectory root
  when (not oldExists && length descriptors == 1) $ do
    let descriptor = root </> head descriptors
    raw <- readFile' descriptor
    writeFile descriptor (renameStageName oldName newName raw)

renameStageName :: String -> String -> String -> String
renameStageName oldName newName =
  unlines . map renameLine . lines
  where
    renameLine raw =
      case break (== ':') raw of
        (key, ':' : value)
          | trim key == "name" && trim value == oldName ->
              "name: " ++ newName
        _ -> raw

renamePackageCabalFile :: FilePath -> String -> String -> IO ()
renamePackageCabalFile root oldName newName = do
  let oldCabal = root </> oldName ++ ".cabal"
      newCabal = root </> newName ++ ".cabal"
  exists <- doesFileExist oldCabal
  when exists $ do
    raw <- readFile' oldCabal
    writeFile oldCabal (renamePackageDescriptor oldName newName raw)
    renamePath oldCabal newCabal

packageDescriptorFiles :: FilePath -> IO [FilePath]
packageDescriptorFiles root = do
  entries <- listDirectory root
  concat <$> mapM walk entries
  where
    walk entry = do
      let path = root </> entry
      isDir <- doesDirectoryExist path
      if isDir
        then
          if entry `elem` generatedNames
            then pure []
            else packageDescriptorFiles path
        else
          pure
            [ path
            | takeExtension path `elem` [".nut", ".cog", ".project", ".wire", ".cabal"]
            ]
    generatedNames =
      [ "dist-newstyle",
        ".build",
        ".install",
        ".test",
        ".buttons",
        ".onepush",
        "bin"
      ]

renamePackageDescriptor :: String -> String -> String -> String
renamePackageDescriptor oldName newName =
  replaceText ("/" ++ oldName ++ "/") ("/" ++ newName ++ "/")
    . replaceText ("\\" ++ oldName ++ "\\") ("\\" ++ newName ++ "\\")
    . replaceText ("name: " ++ oldName) ("name: " ++ newName)
    . replaceText ("package: " ++ oldName) ("package: " ++ newName)
    . replaceText ("package " ++ oldName) ("package " ++ newName)

replaceText :: String -> String -> String -> String
replaceText old new raw
  | null old = raw
  | otherwise =
      case stripPrefix old raw of
        Just rest -> new ++ replaceText old new rest
        Nothing ->
          case raw of
            [] -> []
            c : rest -> c : replaceText old new rest

preserveComment :: String -> String -> String
preserveComment original rewritten =
  case dropWhile (/= '#') original of
    [] -> rewritten
    comment -> rewritten ++ " " ++ comment

deleteGadget :: FilePath -> String -> IO String
deleteGadget file gadget = do
  source <- load file
  assessment <- assessSplitGadget file gadget
  unless (null (splitBlockers assessment)) $
    fail (unlines ("delete-gadget refused:" : map ("  " ++) (splitBlockers assessment)))
  consumers <- collectionJunctionConsumers file (unGizmoName (gizmoName source)) gadget
  unless (null consumers) $
    fail
      ( unlines
          ( ("delete-gadget refused; collection consumers still junction to "
              ++ unGizmoName (gizmoName source)
              ++ ":"
              ++ gadget
              ++ ":"
            )
              : map ("  " ++) consumers
          )
      )
  let gadgetDir = splitSourceGizmoDir assessment </> gadget ++ ".wires"
      authority = file
      remainingLines = splitRemainingLines assessment
      renderedAuthority = unlines remainingLines
  withGizmoTransaction ("delete-gadget-" ++ gadget) [gizmoRoot source] $ do
    removePathForcibly gadgetDir
    writeFile authority renderedAuthority
    checkResult <- load authority >>= checkGizmo
    collectionResult <- checkCollectionIntegrity authority
    pure $
      unlines
        [ "deleted gadget " ++ unGizmoName (gizmoName source) ++ ":" ++ gadget,
          "  removed: " ++ gadgetDir,
          "  authority: " ++ authority,
          trimLine checkResult,
          trimLine collectionResult
        ]

collectionJunctionConsumers :: FilePath -> String -> String -> IO [String]
collectionJunctionConsumers file providerGizmo providerGadget = do
  source <- load file
  let collectionRoot = takeDirectory (gizmoRoot source)
  entries <- sort <$> listDirectory collectionRoot
  let authorities = mapMaybe (collectionAuthorityPath collectionRoot) entries
  concat <$> mapM consumersIn authorities
  where
    target = providerGizmo ++ ":" ++ providerGadget
    consumersIn authority = do
      exists <- doesFileExist authority
      if not exists
        then pure []
        else do
          raw <- readFile authority
          pure
            [ authority ++ ": " ++ line
            | line <- lines raw
            , junctionTargets target line
            ]

junctionTargets :: String -> String -> Bool
junctionTargets target raw =
  case words (takeWhile (/= '#') raw) of
    ("junction" : _consumer : provider : _) -> provider == target
    _ -> False

splitGadget :: FilePath -> String -> IO String
splitGadget file gadget = do
  assessment <- assessSplitGadget file gadget
  unless (splitValid assessment) $
    fail (unlines ("refusing split:" : splitBlockers assessment))
  let gadget = splitGadgetName assessment
      sourceGizmoDir = splitSourceGizmoDir assessment
      sourceGizmoName = splitHostGizmoName assessment
      newGizmoDir = splitRestoreGizmoDir assessment
      newAuth = splitRestoreAuthority assessment
      sourceWires = sourceGizmoDir </> gadget ++ ".wires"
      newWires = newGizmoDir </> gadget ++ ".wires"
      importPath = ".." </> sourceGizmoName ++ ".gizmo" </> sourceGizmoName ++ ".gadgets"
      gadgetLines = splitGadgetLines assessment
      remainingLines = splitRemainingLines assessment
      carriedImports = splitRequiredImportLines assessment
      provenanceNote = splitProvenanceNote assessment
  withGizmoTransaction ("split-" ++ gadget) [sourceGizmoDir, newGizmoDir] $ do
    createDirectoryIfMissing True newGizmoDir
    renamePath sourceWires newWires
    moveIfExists (sourceGizmoDir </> gadget ++ ".bat") (newGizmoDir </> gadget ++ ".bat")
    moveIfExists (sourceGizmoDir </> gadget ++ ".config") (newGizmoDir </> gadget ++ ".config")
    let newLines =
          [ "# split from " ++ sourceGizmoName ++ ".gizmo",
            "gizmo " ++ gadget,
            "",
            "use-gizmo " ++ sourceGizmoName ++ " path=" ++ importPath
          ]
            ++ carriedImports
            ++ [""]
            ++ map (qualifyProviderLine sourceGizmoName) (filter (not . isProvenanceComment) gadgetLines)
    writeFile newAuth (unlines newLines)
    writeFile file (unlines remainingLines)
    -- Recompute the split gadget's cabal.project so cross-gizmo deps get the correct
    -- relative (../) path from the new location.
    _ <- writeEffectiveCabalFor newAuth gadget
    -- Regenerate the split gadget's button lifecycle + onepush for its new home.
    splitGizmo <- load newAuth
    newGadget <- either fail pure (lookupGadget (GadgetName gadget) splitGizmo)
    absWires <- regenerateGadgetLifecycle splitGizmo newGadget gadget newAuth newWires False
    chkNew <- load newAuth >>= checkGizmo
    chkSrc <- load file >>= checkGizmo
    collectionCheck <- checkCollectionIntegrity file
    pure $
      unlines
        ( [ "split gadget: " ++ gadget,
            "into new gizmo: " ++ newAuth,
            "moved gadget: " ++ newWires,
            "junctions qualified to: " ++ sourceGizmoName,
            provenanceNote,
            "phase sequences validated under: " ++ absWires,
            trimLine chkNew,
            trimLine chkSrc,
            trimLine collectionCheck
          ]
            ++ map ("note: " ++) (splitNotes assessment)
        )

-- List gadgets whose merge provenance marks them as restorable gizmo divisions.
discoverDivisions :: FilePath -> IO String
discoverDivisions file = do
  source <- load file
  let hostName = unGizmoName (gizmoName source)
      gizmosRoot = takeDirectory (gizmoRoot source)
      gadgets = map unGadgetName (M.keys (gizmoGadgets source))
  assessments <- mapM (assessSplitGadget file) gadgets
  let restorable = filter (maybe False (const True) . splitProvenance) assessments
      other = filter (isNothing . splitProvenance) assessments
  pure $
    renderDiscoverDivisions file hostName gizmosRoot restorable other

data MergeProvenance
  = FoldedFromGizmo String
  | MovedFromGizmo String
  deriving (Eq, Show)

data SplitAssessment = SplitAssessment
  { splitGadgetName :: String,
    splitHostGizmoName :: String,
    splitSourceGizmoDir :: FilePath,
    splitGizmosRoot :: FilePath,
    splitRestoreGizmoDir :: FilePath,
    splitRestoreAuthority :: FilePath,
    splitGadgetLines :: [String],
    splitRemainingLines :: [String],
    splitRequiredImportLines :: [String],
    splitProvenance :: Maybe MergeProvenance,
    splitValid :: Bool,
    splitBlockers :: [String],
    splitNotes :: [String]
  }

splitProvenanceNote :: SplitAssessment -> String
splitProvenanceNote assess =
  case splitProvenance assess of
    Nothing -> "division restore: manual split (no merge provenance recorded)"
    Just (FoldedFromGizmo source) ->
      "division restore: inverse of merge-gizmo fold from " ++ source ++ ".gizmo"
    Just (MovedFromGizmo source) ->
      "division restore: inverse of merge-gadget move from " ++ source ++ ".gizmo"

assessSplitGadget :: FilePath -> String -> IO SplitAssessment
assessSplitGadget file gadget = do
  source <- load file
  validateSimpleName "gadget" gadget
  let sourceGizmoDir = gizmoRoot source
      gizmosRoot = takeDirectory sourceGizmoDir
      hostName = unGizmoName (gizmoName source)
      newGizmoDir = gizmosRoot </> gadget ++ ".gizmo"
      newAuth = newGizmoDir </> gadget ++ ".gadgets"
      gadgetMissing =
        case lookupGadget (GadgetName gadget) source of
          Left _ -> True
          Right _ -> False
      blockers0 =
        if gadgetMissing
          then ["no such gadget in authority: " ++ gadget]
          else []
  sourceText <- readFile' file
  let sourceLines = lines sourceText
      (gadgetLines, remainingLines) = partitionGadgetLines gadget sourceLines
      requiredImportLines = splitImportLinesFor gadgetLines sourceLines
      blockers1 =
        if null gadgetLines
          then blockers0 ++ ["no authority lines found for gadget: " ++ gadget]
          else blockers0
      provenance = gadgetProvenance gadget gadgetLines
      (blockers2, notes2) = provenanceChecks gadget provenance hostName (blockers1, [])
      reverseBlockers = map reverseJunctionMessage (reverseJunctionConsumers source gadget)
      blockers3 = blockers2 ++ reverseBlockers
  newExists <- doesDirectoryExist newGizmoDir
  let blockers4
        | gadget == hostName = blockers3 ++ ["refusing to split a gadget whose name matches its gizmo"]
        | newExists = blockers3 ++ ["gizmo already exists: " ++ newGizmoDir]
        | otherwise = blockers3
  sourceNotes <- sourceGizmoNotes gizmosRoot provenance
  pure
    SplitAssessment
      { splitGadgetName = gadget,
        splitHostGizmoName = hostName,
        splitSourceGizmoDir = sourceGizmoDir,
        splitGizmosRoot = gizmosRoot,
        splitRestoreGizmoDir = newGizmoDir,
        splitRestoreAuthority = newAuth,
        splitGadgetLines = gadgetLines,
        splitRemainingLines = remainingLines,
        splitRequiredImportLines = requiredImportLines,
        splitProvenance = provenance,
        splitValid = null blockers4,
        splitBlockers = blockers4,
        splitNotes = notes2 ++ sourceNotes
      }

provenanceChecks :: String -> Maybe MergeProvenance -> String -> ([String], [String]) -> ([String], [String])
provenanceChecks gadget provenance hostName (blockers, notes) =
  case provenance of
    Nothing -> (blockers, notes)
    Just (FoldedFromGizmo source)
      | gadget == source ->
          ( blockers,
            notes
              ++ [ "split recreates dissolved gizmo folder " ++ gadget ++ ".gizmo",
                   "restores use-gizmo " ++ hostName ++ " for junctioned libs and programs"
                 ]
          )
      | otherwise ->
          ( blockers
              ++ [ "merge-gizmo fold provenance expects gadget "
                     ++ source
                     ++ ", not "
                     ++ gadget
                 ],
            notes
          )
    Just (MovedFromGizmo source) ->
      ( blockers,
        notes
          ++ [ "split recreates consumer gizmo " ++ gadget ++ ".gizmo (not full " ++ source ++ ".gizmo)",
               "restores use-gizmo " ++ hostName ++ " for junctioned libs and programs"
             ]
      )

sourceGizmoNotes :: FilePath -> Maybe MergeProvenance -> IO [String]
sourceGizmoNotes gizmosRoot provenance =
  case provenance of
    Nothing -> pure []
    Just (FoldedFromGizmo _) -> pure ["original source gizmo folder was dissolved by merge-gizmo"]
    Just (MovedFromGizmo source) -> do
      let sourceDir = gizmosRoot </> source ++ ".gizmo"
          sourceAuth = sourceDir </> source ++ ".gadgets"
      exists <- doesFileExist sourceAuth
      if exists
        then do
          names <- localAuthorityGadgetNames sourceAuth
          pure
            [ "source gizmo still present: "
                ++ source
                ++ ".gizmo ("
                ++ show (length names)
                ++ " gadget(s) remain there)"
            ]
        else pure ["source gizmo folder absent: " ++ source ++ ".gizmo was removed or never recreated"]

reverseJunctionConsumers :: Gizmo -> String -> [GadgetName]
reverseJunctionConsumers g gadget =
  [ junctionConsumer j
    | j <- gizmoJunctions g,
      unGadgetName (junctionProvider j) == gadget,
      junctionConsumer j /= GadgetName gadget
  ]

reverseJunctionMessage :: GadgetName -> String
reverseJunctionMessage consumer =
  unGadgetName consumer
    ++ " junctions to this gadget as a provider (reverse junction; split not supported)"

gadgetProvenance :: String -> [String] -> Maybe MergeProvenance
gadgetProvenance _gadget authorityLines = foldr pick Nothing authorityLines
  where
    pick line acc = case parseProvenanceLine line of
      Just prov -> Just prov
      Nothing -> acc

parseProvenanceLine :: String -> Maybe MergeProvenance
parseProvenanceLine raw =
  let trimmed = dropWhile (== ' ') raw
   in case () of
        _ | "# division: op=merge-gizmo source=" `isPrefixOf` trimmed ->
              case stripSuffix ".gizmo" (drop (length "# division: op=merge-gizmo source=") trimmed) of
                Just source -> Just (FoldedFromGizmo source)
                Nothing -> Nothing
        _ | "# division: op=merge-gadget source=" `isPrefixOf` trimmed ->
              parseDivisionMoved trimmed
        _ | "# merged from " `isPrefixOf` trimmed ->
              case stripSuffix ".gizmo" (drop (length "# merged from ") trimmed) of
                Just source -> Just (FoldedFromGizmo source)
                Nothing -> Nothing
        _ | "# merged gadget " `isPrefixOf` trimmed ->
              parseMergedGadgetComment trimmed
        _ -> Nothing

parseDivisionMoved :: String -> Maybe MergeProvenance
parseDivisionMoved trimmed =
  case stripPrefix "# division: op=merge-gadget source=" trimmed of
    Nothing -> Nothing
    Just rest ->
      case break (== ' ') rest of
        (sourcePart, _) ->
          case stripSuffix ".gizmo" sourcePart of
            Just source -> Just (MovedFromGizmo source)
            Nothing -> Nothing

parseMergedGadgetComment :: String -> Maybe MergeProvenance
parseMergedGadgetComment trimmed =
  case stripPrefix "# merged gadget " trimmed of
    Nothing -> Nothing
    Just rest ->
      case breakOn " from " rest of
        (_, src) | not (null src) ->
          case stripSuffix ".gizmo" src of
            Just source -> Just (MovedFromGizmo source)
            Nothing -> Nothing
        _ -> Nothing

breakOn :: String -> String -> (String, String)
breakOn needle haystack =
  case findSubstring needle haystack of
    Nothing -> (haystack, "")
    Just idx ->
      let (before, after) = splitAt idx haystack
          rest = drop (length needle) after
       in (before, rest)

findSubstring :: String -> String -> Maybe Int
findSubstring needle haystack = go 0
  where
    go idx
      | idx + length needle > length haystack = Nothing
      | take (length needle) (drop idx haystack) == needle = Just idx
      | otherwise = go (idx + 1)

divisionComment :: String -> String -> Maybe String -> String
divisionComment op source mGadget =
  case mGadget of
    Nothing -> "# division: op=" ++ op ++ " source=" ++ source ++ ".gizmo"
    Just gadget -> "# division: op=" ++ op ++ " source=" ++ source ++ ".gizmo gadget=" ++ gadget

renderDiscoverDivisions ::
  FilePath ->
  String ->
  FilePath ->
  [SplitAssessment] ->
  [SplitAssessment] ->
  String
renderDiscoverDivisions file hostName gizmosRoot restorable other =
  unlines
    ( [ "gizmo divisions for " ++ file ++ ":",
        "host gizmo: " ++ hostName,
        ""
      ]
        ++ if null restorable
          then ["no merge-restorable divisions recorded (no division/merge provenance comments).", ""]
          else
            ("merge-restorable divisions (split inverts a prior junction+merge):" : map renderDivision restorable)
              ++ [""]
        ++ restorationPlan restorable hostName
        ++ if null other
          then []
          else
            [ "other splittable gadgets (no merge provenance; manual split only):",
              ""
            ]
              ++ map renderOtherDivision other
              ++ [""]
    )
  where
    renderDivision assess =
      let gadget = splitGadgetName assess
          status = if splitValid assess then "valid" else "blocked"
          op =
            case splitProvenance assess of
              Just (FoldedFromGizmo source) -> "merge-gizmo fold from " ++ source ++ ".gizmo"
              Just (MovedFromGizmo source) -> "merge-gadget move from " ++ source ++ ".gizmo"
              Nothing -> "unknown"
          cmd = "detach " ++ gadget
       in unlines
            ( [ "  " ++ gadget ++ "  [" ++ status ++ "]  " ++ op,
                "    restore: " ++ takeFileName (splitRestoreGizmoDir assess),
                "    command: " ++ cmd
              ]
                ++ map ("    blocker: " ++) (splitBlockers assess)
                ++ map ("    note: " ++) (splitNotes assess)
                ++ [""]
            )
    renderOtherDivision assess =
      let gadget = splitGadgetName assess
          status = if splitValid assess then "valid" else "blocked"
       in unlines
            ( [ "  " ++ gadget ++ "  [" ++ status ++ "]",
                "    command: detach " ++ gadget
              ]
                ++ map ("    blocker: " ++) (splitBlockers assess)
                ++ [""]
            )
    restorationPlan assesses host =
      case assesses of
        [] -> []
        _ ->
          let folds = [a | a <- assesses, isFoldProvenance (splitProvenance a)]
              moves = [a | a <- assesses, isMoveProvenance (splitProvenance a)]
           in
            [ "restoration plan:",
              ""
            ]
              ++ (if null folds
                    then []
                    else
                      map
                        ( \a ->
                            "  detach "
                              ++ splitGadgetName a
                              ++ "  -> restores "
                              ++ splitGadgetName a
                              ++ ".gizmo (full merge-gizmo inverse; use-gizmo "
                              ++ host
                              ++ ")"
                        )
                        folds
                 )
              ++ (if null moves
                    then []
                    else
                      [ "  partial merge-gadget moves restore consumer gizmos only; to reassemble a"
                          ++ " dissolved source gizmo, detach each moved gadget then merge-gadget"
                          ++ " them back into a recreated source authority."
                      ]
                        ++ map
                          ( \a ->
                              let source = case splitProvenance a of
                                    Just (MovedFromGizmo s) -> s
                                    _ -> "?"
                               in "    detach "
                                    ++ splitGadgetName a
                                    ++ "  -> "
                                    ++ splitGadgetName a
                                    ++ ".gizmo (from "
                                    ++ source
                                    ++ ".gizmo)"
                          )
                          moves
                 )
              ++ [""]

isFoldProvenance :: Maybe MergeProvenance -> Bool
isFoldProvenance (Just (FoldedFromGizmo _)) = True
isFoldProvenance _ = False

isMoveProvenance :: Maybe MergeProvenance -> Bool
isMoveProvenance (Just (MovedFromGizmo _)) = True
isMoveProvenance _ = False

localAuthorityGadgetNames :: FilePath -> IO [String]
localAuthorityGadgetNames auth = do
  text <- readFile' auth
  case Parser.parseGizmoText auth text of
    Left _ -> pure []
    Right g -> pure (map unGadgetName (M.keys (gizmoGadgets g)))

-- Partition an authority's lines into those declaring/using a gadget (as consumer)
-- and the rest.
partitionGadgetLines :: String -> [String] -> ([String], [String])
partitionGadgetLines gadget = foldr classify ([], [])
  where
    classify raw (mine, rest)
      | belongsToGadget gadget raw = (raw : mine, rest)
      | otherwise = (mine, raw : rest)

isSplitFromComment :: String -> Bool
isSplitFromComment raw =
  let trimmed = dropWhile (== ' ') raw
   in take 13 trimmed == "# split from "

isMergedFromComment :: String -> Bool
isMergedFromComment raw =
  let trimmed = dropWhile (== ' ') raw
   in take 14 trimmed == "# merged from "

isProvenanceComment :: String -> Bool
isProvenanceComment raw =
  let trimmed = dropWhile (== ' ') raw
   in isSplitFromComment raw
        || isMergedFromComment raw
        || take 15 trimmed == "# merged gadget "
        || take 11 trimmed == "# division: "

belongsToGadget :: String -> String -> Bool
belongsToGadget gadget raw = case words (takeWhile (/= '#') raw) of
  ("gadget" : g : _) -> g == gadget
  ("expose-lib" : g : _) -> g == gadget
  ("expose-bin" : g : _) -> g == gadget
  ("junction" : c : _) -> c == gadget
  _ -> gadgetMarker
  where
    trimmed = dropWhile (== ' ') raw
    hasPrefix p s = take (length p) s == p
    gadgetMarker =
      hasPrefix ("# merged from " ++ gadget ++ ".gizmo") trimmed
        || hasPrefix ("# merged gadget " ++ gadget ++ " ") trimmed
        || hasPrefix ("# division: op=merge-gizmo source=" ++ gadget ++ ".gizmo") trimmed
        || ( "# division: op=merge-gadget source=" `isPrefixOf` trimmed
               && ("gadget=" ++ gadget) `isInfixOf` trimmed
           )

-- Qualify a junction's provider with the source gizmo name (self -> machine:self)
-- so it resolves across the new gizmo boundary. Non-junction lines pass through.
qualifyProviderLine :: String -> String -> String
qualifyProviderLine gizmoName raw = case words raw of
  ("junction" : consumer : provider : rest) ->
    unwords ("junction" : consumer : qualify provider : rest)
  _ -> raw
  where
    qualify p = if ':' `elem` p then p else gizmoName ++ ":" ++ p

splitImportLinesFor :: [String] -> [String] -> [String]
splitImportLinesFor gadgetLines sourceLines =
  filter requiredImport sourceLines
  where
    aliases = nub (mapMaybe qualifiedProviderAlias (junctionProviders gadgetLines))
    requiredImport raw =
      case words (takeWhile (/= '#') raw) of
        ("use-gizmo" : alias : _) -> alias `elem` aliases
        _ -> False

qualifiedProviderAlias :: String -> Maybe String
qualifiedProviderAlias provider =
  case break (== ':') provider of
    (alias, ':' : _) -> Just alias
    _ -> Nothing

-- Move one gadget from a source gizmo into a target gizmo. Merge is only allowed
-- between junctioned gizmos (an existing use-gizmo link); otherwise essential
-- libraries or binaries would be lost. Junctions are requalified for the target:
-- providers reached via an import of the target collapse to intra-target
-- (machine:self -> self); providers that stay in the source must already be
-- reachable from the target via use-gizmo. The gadget's lines leave the source
-- authority; its cabal/buttons/onepush regenerate.
mergeGadget :: FilePath -> FilePath -> String -> IO String
mergeGadget targetFile sourceFile gadget = do
  target <- load targetFile
  sourceParsed <- Parser.parseGizmoFile sourceFile >>= either (fail . Parser.renderParseError) pure
  validateSimpleName "gadget" gadget
  unless (M.member (GadgetName gadget) (gizmoGadgets sourceParsed)) $
    fail ("source gizmo has no gadget: " ++ gadget)
  when (M.member (GadgetName gadget) (gizmoGadgets target)) $
    fail ("target gizmo already has a gadget named " ++ gadget)
  let targetGizmoDir = gizmoRoot target
      sourceGizmoDir = gizmoRoot sourceParsed
      sourceGizmoName = unGizmoName (gizmoName sourceParsed)
      sourceWires = sourceGizmoDir </> gadget ++ ".wires"
      movedWires = targetGizmoDir </> gadget ++ ".wires"
  movedExists <- doesDirectoryExist movedWires
  when movedExists (fail ("target already contains a gadget folder: " ++ movedWires))
  targetAuthCanon <- canonicalizePath targetFile
  sourceAuthCanon <- canonicalizePath sourceFile
  when (targetAuthCanon == sourceAuthCanon) $
    fail "refusing to merge a gadget within the same gizmo authority"
  aliasesToTarget <-
    map fst
      <$> filterM
        (\(_, p) -> importsAuthority targetAuthCanon p)
        (M.toList (gizmoImports sourceParsed))
  sourceText <- readFile' sourceFile
  let (gadgetLines, remainingLines) = partitionGadgetLines gadget (lines sourceText)
  when (null gadgetLines) (fail ("no authority lines found for gadget: " ++ gadget))
  let targetGadgets = M.keys (gizmoGadgets target)
      sourceGadgets = M.keys (gizmoGadgets sourceParsed)
      (foldedLines, needsSourceImport) =
        requalifyMergeGadget aliasesToTarget sourceGizmoName targetGadgets sourceGadgets gadgetLines
  requireJunctionedGizmos targetAuthCanon sourceAuthCanon (gizmoImports target) (gizmoImports sourceParsed)
  when needsSourceImport $
    unlessM (authorityImportedBy sourceAuthCanon (gizmoImports target)) $
      fail
        ( "merge-gadget refuses: gadget junctions providers still in "
            ++ sourceGizmoName
            ++ "; the target must already use-gizmo that source before merge"
        )
  when (junctionsNeedTargetImport gadgetLines targetGadgets aliasesToTarget) $
    fail
      ( "merge-gadget refuses: gadget junctions reference the target via a use-gizmo alias"
          ++ " but the source gizmo does not import the target authority"
      )
  withGizmoTransaction ("merge-" ++ gadget) [targetGizmoDir, sourceGizmoDir] $ do
    renamePath sourceWires movedWires
    moveIfExists (sourceGizmoDir </> gadget ++ ".bat") (targetGizmoDir </> gadget ++ ".bat")
    moveIfExists (sourceGizmoDir </> gadget ++ ".config") (targetGizmoDir </> gadget ++ ".config")
    appendFile targetFile $
      unlines
        ( "" :
            divisionComment "merge-gadget" sourceGizmoName (Just gadget)
              : ("# merged gadget " ++ gadget ++ " from " ++ sourceGizmoName ++ ".gizmo")
              : foldedLines
        )
    writeFile sourceFile (unlines remainingLines)
    _ <- writeEffectiveCabalFor targetFile gadget
    folded <- load targetFile
    movedGadget <- either fail pure (lookupGadget (GadgetName gadget) folded)
    absWires <- regenerateGadgetLifecycle folded movedGadget gadget targetFile movedWires False
    chkT <- load targetFile >>= checkGizmo
    chkS <- load sourceFile >>= checkGizmo
    collectionCheck <- checkCollectionIntegrity targetFile
    pure $
      unlines
        [ "merged gadget: " ++ gadget,
          "from: " ++ sourceFile,
          "into: " ++ targetFile,
          "moved gadget: " ++ movedWires,
          "collapsed aliases: " ++ (if null aliasesToTarget then "(none)" else unwords aliasesToTarget),
          "phase sequences validated under: " ++ absWires,
          trimLine chkT,
          trimLine chkS,
          trimLine collectionCheck
        ]

-- Merge is only legal between gizmos that already share a use-gizmo link (either
-- direction). Without that junction, moving a gadget can strand library/bin surfaces.
requireJunctionedGizmos ::
  FilePath ->
  FilePath ->
  M.Map String FilePath ->
  M.Map String FilePath ->
  IO ()
requireJunctionedGizmos targetCanon sourceCanon targetImports sourceImports = do
  targetImportsSource <- authorityImportedBy sourceCanon targetImports
  sourceImportsTarget <- authorityImportedBy targetCanon sourceImports
  unless (targetImportsSource || sourceImportsTarget) $
    fail
      ( "refusing merge between unjunctioned gizmos: add use-gizmo between the authorities"
          ++ " before merge (otherwise essential libraries or binaries are lost)"
      )

importsAuthority :: FilePath -> FilePath -> IO Bool
importsAuthority canon path = do
  exists <- doesFileExist path
  if not exists then pure False else (== canon) <$> canonicalizePath path

authorityImportedBy :: FilePath -> M.Map String FilePath -> IO Bool
authorityImportedBy canon imports =
  or <$> mapM (importsAuthority canon) (M.elems imports)

unlessM :: IO Bool -> IO () -> IO ()
unlessM check action = do
  ok <- check
  unless ok action

-- True when a moving gadget's junction lines reference target gadgets through a
-- use-gizmo alias that the source authority does not actually import.
junctionsNeedTargetImport :: [String] -> [GadgetName] -> [String] -> Bool
junctionsNeedTargetImport lines targetGadgets aliasesToTarget =
  any needsTargetImport (junctionProviders lines)
  where
    needsTargetImport provider =
      case break (== ':') provider of
        (alias, ':' : gadget) ->
          GadgetName gadget `elem` targetGadgets && alias `notElem` aliasesToTarget
        _ -> False

junctionProviders :: [String] -> [String]
junctionProviders =
  mapMaybe
    ( \raw -> case words (takeWhile (/= '#') raw) of
        ("junction" : _ : provider : _) -> Just provider
        _ -> Nothing
    )

-- Requalify a moving gadget's junction providers for the target gizmo. Returns the
-- rewritten lines and whether a use-gizmo import back to the source is now needed.
requalifyMergeGadget :: [String] -> String -> [GadgetName] -> [GadgetName] -> [String] -> ([String], Bool)
requalifyMergeGadget targetAliases sourceGizmoName targetGadgets sourceGadgets = foldr step ([], False)
  where
    step raw (acc, imp) = case words raw of
      ("junction" : consumer : provider : rest) ->
        let (p', needImp) = requalify provider
         in (unwords ("junction" : consumer : p' : rest) : acc, imp || needImp)
      _ -> (raw : acc, imp)
    requalify provider = case break (== ':') provider of
      (alias, ':' : x)
        | alias `elem` targetAliases -> (x, False)
        | otherwise -> (provider, False)
      _
        | GadgetName provider `elem` targetGadgets -> (provider, False)
        | GadgetName provider `elem` sourceGadgets -> (sourceGizmoName ++ ":" ++ provider, True)
        | otherwise -> (provider, False)

-- Rewrite a source authority's body for folding into the target: drop its gizmo
-- header, drop the imports that pointed at the target, collapse qualified junction
-- providers (alias:gadget -> gadget) for those aliases, and keep gadget/expose and
-- any remaining (still cross-gizmo) lines verbatim.
mergedAuthorityLines :: [String] -> [String] -> [String]
mergedAuthorityLines collapsedAliases = concatMap rewrite
  where
    rewrite raw = case words (takeWhile (/= '#') raw) of
      [] -> []
      ("gizmo" : _) -> []
      ("use-gizmo" : alias : _) | alias `elem` collapsedAliases -> []
      ("junction" : consumer : provider : rest) ->
        [unwords ("junction" : consumer : collapseProvider provider : rest)]
      _ -> [raw]
    collapseProvider provider = case break (== ':') provider of
      (alias, ':' : gadget) | alias `elem` collapsedAliases -> gadget
      _ -> provider

resolveDeletableGizmoPath :: FilePath -> FilePath -> IO FilePath
resolveDeletableGizmoPath file requested = do
  source <- load file
  let gizmosRoot = takeDirectory (gizmoRoot source)
      target = normalise (if isRelative requested then gizmosRoot </> requested else requested)
      base = takeFileName (dropTrailingPathSeparator target)
  name <- case stripSuffix ".gizmo" base of
    Just value -> do
      validateSimpleName "gizmo" value
      pure value
    Nothing -> fail ("refusing to delete path that is not a .gizmo folder: " ++ requested)
  let authority = target </> name ++ ".gadgets"
      wiresRoot = target </> name ++ ".wires"
  checkGizmoPathBoundary source gizmosRoot target
  authExists <- doesFileExist authority
  wiresExists <- doesDirectoryExist wiresRoot
  if authExists
    then do
      authText <- readFile authority
      entries <- listDirectory target
      if wiresExists
        then
          unless (("gizmo " ++ name) `elem` lines authText && ("gadget " ++ name ++ " root=" ++ name ++ ".wires") `isPrefixOfAny` lines authText) $
            fail ("refusing to delete gizmo whose authority does not match expected generated shape: " ++ authority)
        else
          unless (entries == [name ++ ".gadgets"] && emptyAuthorityOnlyGizmo name authText) $
            fail ("refusing to delete non-agent-shaped gizmo: " ++ target)
      pure target
    else do
      entries <- listDirectory target
      unless (wiresExists && all (`elem` [name ++ ".wires"]) entries) $
        fail ("refusing to delete authority-less gizmo unless only matching wires folder remains: " ++ target)
      pure target

emptyAuthorityOnlyGizmo :: String -> String -> Bool
emptyAuthorityOnlyGizmo name raw =
  hasHeader && all allowedDirective (lines raw)
  where
    hasHeader = ("gizmo " ++ name) `elem` lines raw
    allowedDirective line =
      case words (takeWhile (/= '#') line) of
        [] -> True
        ["gizmo", declared] -> declared == name
        ("use-gizmo" : _) -> True
        _ -> False

resolveGeneratedGizmoPath :: FilePath -> FilePath -> IO (String, FilePath, FilePath, FilePath)
resolveGeneratedGizmoPath file requested = do
  source <- load file
  let gizmosRoot = takeDirectory (gizmoRoot source)
      target = normalise (if isRelative requested then gizmosRoot </> requested else requested)
      base = takeFileName (dropTrailingPathSeparator target)
  name <- case stripSuffix ".gizmo" base of
    Just value -> do
      validateSimpleName "gizmo" value
      pure value
    Nothing -> fail ("refusing to delete path that is not a .gizmo folder: " ++ requested)
  let authority = target </> name ++ ".gadgets"
      wiresRoot = target </> name ++ ".wires"
  checkGizmoPathBoundary source gizmosRoot target
  authExists <- doesFileExist authority
  wiresExists <- doesDirectoryExist wiresRoot
  unless (authExists && wiresExists) $
    fail ("refusing to delete non-agent-shaped gizmo: " ++ target)
  authText <- readFile authority
  unless (("gizmo " ++ name) `elem` lines authText && ("gadget " ++ name ++ " root=" ++ name ++ ".wires") `isPrefixOfAny` lines authText) $
    fail ("refusing to delete gizmo whose authority does not match expected generated shape: " ++ authority)
  pure (name, target, authority, wiresRoot)

checkGizmoPathBoundary :: Gizmo -> FilePath -> FilePath -> IO ()
checkGizmoPathBoundary source gizmosRoot target = do
  targetExists <- doesDirectoryExist target
  unless targetExists (fail ("gizmo does not exist: " ++ target))
  sourceRoot <- canonicalizePath (gizmoRoot source)
  targetRoot <- canonicalizePath target
  parentRoot <- canonicalizePath gizmosRoot
  targetParent <- canonicalizePath (takeDirectory target)
  unless (targetParent == parentRoot) $
    fail ("refusing to delete outside gizmos root: " ++ target)
  when (targetRoot == sourceRoot) $
    fail ("refusing to delete active source gizmo: " ++ target)

stripSuffix :: String -> String -> Maybe String
stripSuffix suffix value =
  let n = length value - length suffix
   in if n >= 0 && drop n value == suffix
        then Just (take n value)
        else Nothing

isPrefixOfAny :: String -> [String] -> Bool
isPrefixOfAny prefixValue =
  any (\line -> take (length prefixValue) line == prefixValue)

agentGizmoAuthority :: String -> String -> FilePath -> String
agentGizmoAuthority name engine cabalProject =
  unlines
    [ "gizmo " ++ name,
      "",
      "use-gizmo machine path=../machine.gizmo/machine.gadgets",
      "",
      "gadget " ++ name ++ " root=" ++ name ++ ".wires cabal=" ++ cabalProject,
      defaultExposeBinLine name engine (name ++ ".wires"),
      "",
      "junction " ++ name ++ " machine:self libs=folders bins=buttons,wires,garrage,gofur,codfish",
      "junction " ++ name ++ " machine:gizmos-and-gadgets bins=operations-hs,gizmo-runtime,merlin"
    ]

defaultExposeBinLine :: String -> String -> FilePath -> String
defaultExposeBinLine gadget exe wiresDir =
  "expose-bin " ++ gadget ++ " " ++ exe ++ " path=" ++ authorityPath (wiresDir </> "bin")

authorityPath :: FilePath -> String
authorityPath =
  map (\c -> if c == '\\' then '/' else c) . normalise

primaryEngineFromCabalProject :: String -> FilePath -> String
primaryEngineFromCabalProject gadgetName cabalProject =
  case inferEngineFromCabalProject cabalProject of
    Just engine -> engine
    Nothing -> gadgetName

inferEngineFromCabalProject :: FilePath -> Maybe String
inferEngineFromCabalProject cabalProject =
  case reverse (splitDirectories (normalise cabalProject)) of
    "cabal.project" : engine : "projects" : _ -> Just engine
    _ -> Nothing

ensureDefaultExposeBin :: FilePath -> String -> IO ()
ensureDefaultExposeBin authority gadgetName = do
  g <- load authority
  gadget <- either fail pure (lookupGadget (GadgetName gadgetName) g)
  when (null (gadgetExposedBins gadget)) $ do
    text <- readFile' authority
    let engine = primaryEngineFromCabalProject gadgetName (gadgetCabalProject gadget)
        wiresDir = takeFileName (normalise (gadgetRoot gadget))
        exposeLine = defaultExposeBinLine gadgetName engine wiresDir
        patched = insertAfterGadgetDecl gadgetName exposeLine (lines text)
    writeFile authority (unlines patched)

insertAfterGadgetDecl :: String -> String -> [String] -> [String]
insertAfterGadgetDecl gadget newLine lines =
  let (before, after) = break (isGadgetDecl gadget) lines
   in case after of
        [] -> lines ++ [newLine]
        (gadgetLine : rest) -> before ++ [gadgetLine, newLine] ++ rest

isGadgetDecl :: String -> String -> Bool
isGadgetDecl gadget raw =
  case words (takeWhile (/= '#') raw) of
    ("gadget" : g : _) -> g == gadget
    _ -> False

phaseSequenceRelPaths :: [(String, FilePath)]
phaseSequenceRelPaths =
  [ ("build", ".build" </> "build.buttons"),
    ("install", ".install" </> "install.buttons"),
    ("test", ".test" </> "test.buttons")
  ]

phaseSequenceForGenerator :: String -> Maybe FilePath
phaseSequenceForGenerator gen =
  case gen of
    "garrage" -> lookup "build" phaseSequenceRelPaths
    "gofur" -> lookup "install" phaseSequenceRelPaths
    "wires" -> lookup "test" phaseSequenceRelPaths
    _ -> Nothing

-- After a gadget's .wires root moves, the phase aggregator files (.build/.install/.test
-- *.buttons) still hold absolute paths to the old location. Regenerate them against the
-- canonical wires root, refresh onepush + junction rewrites, then fail fast if any entry
-- still points outside the new home.
regenerateGadgetLifecycle :: Gizmo -> Gadget -> String -> FilePath -> FilePath -> Bool -> IO FilePath
regenerateGadgetLifecycle _gizmo _gadget gadgetName auth wiresRoot installOnly = do
  gizmo' <- load auth
  gadget' <- either fail pure (lookupGadget (GadgetName gadgetName) gizmo')
  absWires <- canonicalizePath =<< makeAbsolute wiresRoot
  _ <- writeEffectiveCabalFor auth gadgetName
  -- Two-tier deploy scripts for every executable-producing package, so the
  -- flip-flop that lets a tool rebuild itself exists across the board rather
  -- than only where someone thought to write it by hand.
  inferEstablishPackageRoots absWires >>= ensureBootstrapDeploy gizmo' gadget'
  let generators = ["garrage", "gofur"] ++ if installOnly then [] else ["wires"]
  forM_ generators $ \gen ->
    case phaseSequenceForGenerator gen of
      Just _phaseRel ->
        -- Existence is not validity. A moved collection can retain an aggregate
        -- whose relative endpoint resolves outside the gadget. Regeneration is
        -- deterministic and stamp-aware, so refresh always rewrites each
        -- selected phase before validation.
        runGrantedProgram gizmo' gadget' (GadgetName gadgetName) gen ["--generate-buttons", absWires]
      Nothing ->
        runGrantedProgram gizmo' gadget' (GadgetName gadgetName) gen ["--generate-buttons", absWires]
  writeGadgetLifecycleEndpoints auth gadgetName absWires
  junctionButtons auth gadgetName absWires
  validatePhaseSequences absWires installOnly
  pure absWires

clearStalePhaseSequences :: FilePath -> IO ()
clearStalePhaseSequences absWires =
  forM_ (map snd phaseSequenceRelPaths) $ \rel -> do
    let path = absWires </> rel
    exists <- doesFileExist path
    when exists (removePathForcibly path)

validatePhaseSequences :: FilePath -> Bool -> IO ()
validatePhaseSequences absWires installOnly = do
  wiresCanon <- canonicalizePath absWires
  let phases = if installOnly then take 2 phaseSequenceRelPaths else phaseSequenceRelPaths
  forM_ phases $ \(label, rel) -> do
    let seqPath = wiresCanon </> rel
    exists <- doesFileExist seqPath
    unless exists (fail ("missing phase sequence after regenerate: " ++ seqPath))
    text <- readFile' seqPath
    let entries = filter (not . null) (map trimWhitespace (lines text))
    forM_ entries (validateSequenceEntry wiresCanon label seqPath)

validateSequenceEntry :: FilePath -> String -> FilePath -> String -> IO ()
validateSequenceEntry wiresCanon label seqPath entry = do
  let candidate =
        if isAbsolute entry
          then normalise entry
          else normalise (takeDirectory seqPath </> entry)
  exists <- doesFileExist candidate
  unless exists (fail ("stale " ++ label ++ " sequence entry: " ++ candidate ++ " (in " ++ seqPath ++ ")"))
  candidateCanon <- canonicalizePath candidate
  unless (wiresCanon `isPathPrefixOf` candidateCanon) $
    fail ("sequence entry outside wires root (" ++ wiresCanon ++ "): " ++ candidate ++ " (in " ++ seqPath ++ ")")

isPathPrefixOf :: FilePath -> FilePath -> Bool
isPathPrefixOf parent child =
  let parentNorm = normalise (addTrailingPathSeparator parent)
      childNorm = normalise child
   in childNorm == parentNorm || parentNorm `isPrefixOf` childNorm

trimWhitespace :: String -> String
trimWhitespace = reverse . dropWhile isSpace . reverse . dropWhile isSpace

runGrantedProgram :: Gizmo -> Gadget -> GadgetName -> String -> [String] -> IO ()
runGrantedProgram source consumer consumerName program args = do
  resolution <- resolveProgram source consumerName (ExeName program) >>= either fail pure
  absoluteProgram <- makeAbsolute (resolvedPath resolution)
  absoluteWorkdir <- makeAbsolute (gadgetRoot consumer)
  code <- runProgram absoluteProgram absoluteWorkdir args
  case code of
    ExitSuccess -> pure ()
    ExitFailure n -> fail (program ++ " exited with code " ++ show n)

junctionButtons :: FilePath -> String -> FilePath -> IO ()
junctionButtons auth gadget wiresRoot = do
  g <- load auth
  collectionRoot <- makeAbsolute (takeDirectory (gizmoRoot g))
  runtime <- resolveProgram g (GadgetName gadget) (ExeName "gizmo-runtime") >>= either fail pure
  runtimeExe <- makeAbsolute (resolvedPath runtime)
  authPath <- makeAbsolute auth
  rootPath <- makeAbsolute wiresRoot
  buttonFiles <- findButtonFiles rootPath
  forM_ buttonFiles (rewriteButtonFile collectionRoot runtimeExe authPath gadget rootPath)

findButtonFiles :: FilePath -> IO [FilePath]
findButtonFiles root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else do
      entries <- listDirectory root
      fmap concat $
        forM entries $ \entry -> do
          let path = root </> entry
          isDir <- doesDirectoryExist path
          isFile <- doesFileExist path
          if isDir
            then findButtonFiles path
            else pure [path | isFile && takeExtension path == ".button"]

rewriteButtonFile :: FilePath -> FilePath -> FilePath -> String -> FilePath -> FilePath -> IO ()
rewriteButtonFile collectionRoot runtimeExe auth gadget wiresRoot path = do
  text <- readFile path
  case reads text of
    [((endpoint, argument), rest)] | all (`elem` " \r\n\t") rest ->
      case rewriteButtonContent collectionRoot runtimeExe auth gadget wiresRoot endpoint argument of
        Nothing -> pure ()
        Just rewritten ->
          let entry = rewritten ++ "\n"
           in when (text /= entry) (writeFile path entry)
    _ -> pure ()

-- Junction a local tool button through gizmo-runtime, or refresh an already
-- junctioned button whose baked runtime path went stale (e.g. projects/host ? bin).
rewriteButtonContent :: FilePath -> FilePath -> FilePath -> String -> FilePath -> FilePath -> String -> Maybe String
rewriteButtonContent collectionRoot runtimeExe auth gadget wiresRoot endpoint argument =
  case junctionProgramName endpoint of
    Just program -> Just (junctionButtonTuple collectionRoot runtimeExe auth gadget wiresRoot program argument)
    Nothing
      | isGizmoRuntimeEndpoint endpoint ->
          parseRunProgramInArgument argument >>= \(program, innerArg) ->
            Just (junctionButtonTuple collectionRoot runtimeExe auth gadget wiresRoot program innerArg)
    _ -> Nothing

junctionButtonTuple :: FilePath -> FilePath -> FilePath -> String -> FilePath -> String -> String -> String
junctionButtonTuple collectionRoot runtimeExe auth gadget wiresRoot program argument =
  show
    ( anchored runtimeExe,
      unwords
        ( map quoteArg ["run-program-in", anchored auth, gadget, program, anchored wiresRoot]
            ++ [junctionArgument wiresRoot argument]
        )
    )
  where
    anchored target = normalise ("{{collection-root}}" </> relativePathFrom collectionRoot target)

isGizmoRuntimeEndpoint :: FilePath -> Bool
isGizmoRuntimeEndpoint endpoint =
  map toLower (dropExtension (takeFileName endpoint)) == "gizmo-runtime"

parseRunProgramInArgument :: String -> Maybe (String, String)
parseRunProgramInArgument argument = do
  tokens <- parseQuotedWords argument
  guard (length tokens >= 6)
  guard (tokens !! 0 == "run-program-in")
  let program = tokens !! 3
      innerArg = unwords (drop 5 tokens)
  pure (program, innerArg)

parseQuotedWords :: String -> Maybe [String]
parseQuotedWords s = go (dropWhile isSpace s) []
  where
    go [] acc = Just (reverse acc)
    go ('"' : xs) acc =
      case break (== '"') xs of
        (token, '"' : rest) -> go (dropWhile isSpace rest) (token : acc)
        _ -> Nothing
    go (c : xs) acc
      | isSpace c = go xs acc
      | otherwise =
          let (token, rest) = break isSpace (c : xs)
           in go (dropWhile isSpace rest) (token : acc)

junctionProgramName :: FilePath -> Maybe String
junctionProgramName endpoint =
  let base = map toLower (dropExtension (takeFileName endpoint))
   in if base `elem` ["buttons", "wires", "garrage", "gofur", "codfish"]
        then Just base
        else Nothing

quoteArg :: String -> String
quoteArg value =
  "\"" ++ concatMap escape value ++ "\""
  where
    escape '"' = "\\\""
    escape c = [c]

junctionArgument :: FilePath -> String -> String
junctionArgument wiresRoot argument =
  case words argument of
    option : ".." : rest -> unwords (option : quoteArg wiresRoot : rest)
    _ -> argument

-- | Materialise the complete lifecycle surface of every gadget.  Installer is
-- the build/install half of onepush, so it remains represented by onepush's
-- --install-only mode.  Uninstall is a separate endpoint because Elliot and the
-- collection uninstaller address it directly through the capability gate.
writeGadgetLifecycleEndpoints :: FilePath -> String -> FilePath -> IO ()
writeGadgetLifecycleEndpoints auth gadget root = do
  g <- load auth
  runtime <- resolveProgram g (GadgetName gadget) (ExeName "gizmo-runtime") >>= either fail pure
  runtimeExe <- makeAbsolute (resolvedPath runtime)
  authPath <- makeAbsolute auth
  rootPath <- makeAbsolute root
  -- makeRelative only removes a matching path prefix.  These targets normally
  -- live in sibling gadget roots, so use the collection-aware relative path
  -- calculation which can walk upwards without persisting an absolute path.
  let runtimeRelative = normalise (relativePathFrom rootPath runtimeExe)
      authRelative = normalise (relativePathFrom rootPath authPath)
  when (isAbsolute runtimeRelative || isAbsolute authRelative) $
    fail ("gadget lifecycle endpoints must resolve inside one relocatable collection: " ++ rootPath)
  writeFile (root </> "onepush.bat") (renderOnepushBat runtimeRelative authRelative gadget)
  writeFile (root </> "onepush.sh") (renderOnepushSh runtimeRelative authRelative gadget)
  writeFile (root </> "uninstaller.bat") (renderUninstallerBat runtimeRelative authRelative gadget)
  writeFile (root </> "uninstaller.sh") (renderUninstallerSh runtimeRelative authRelative gadget)

-- | A generated uninstaller delegates to GizmoRuntime's single scoped clean
-- implementation.  Its persisted paths are relative to the gadget root, so a
-- moved collection or scratchpad never calls back into the generating tree.
renderUninstallerBat :: FilePath -> FilePath -> String -> String
renderUninstallerBat runtimeRelative authRelative gadget =
  unlines
    [ "@echo off",
      "setlocal EnableExtensions",
      "set \"ROOT=%~dp0.\"",
      "set \"RUNTIME_EXE=%ROOT%\\" ++ runtimeRelative ++ "\"",
      "set \"GADGETS_FILE=%ROOT%\\" ++ authRelative ++ "\"",
      "if not \"%~1\"==\"\" (",
      "  echo uninstaller accepts no arguments",
      "  exit /b 2",
      ")",
      "if not exist \"%RUNTIME_EXE%\" (",
      "  echo gizmo runtime not found: %RUNTIME_EXE%",
      "  exit /b 1",
      ")",
      "\"%RUNTIME_EXE%\" clean \"%GADGETS_FILE%\" \"" ++ gadget ++ "\"",
      "exit /b %ERRORLEVEL%"
    ]

renderUninstallerSh :: FilePath -> FilePath -> String -> String
renderUninstallerSh runtimeRelative authRelative gadget =
  unlines
    [ "#!/usr/bin/env sh",
      "set -eu",
      "ROOT=$(CDPATH= cd -- \"$(dirname -- \"$0\")\" && pwd)",
      "if [ \"$#\" -ne 0 ]; then echo 'uninstaller accepts no arguments' >&2; exit 2; fi",
      "RUNTIME_EXE=\"$ROOT/" ++ toPosixPath runtimeRelative ++ "\"",
      "GADGETS_FILE=\"$ROOT/" ++ toPosixPath authRelative ++ "\"",
      "if [ ! -x \"$RUNTIME_EXE\" ]; then echo \"gizmo runtime not found: $RUNTIME_EXE\" >&2; exit 1; fi",
      "\"$RUNTIME_EXE\" clean \"$GADGETS_FILE\" " ++ quoteSh gadget
    ]

-- | Render a gadget's onepush.bat.
--
-- Delayed expansion is required, not stylistic. The buttons-resolution step
-- below sets RESOLVE_FILE and then reads it inside one parenthesised block,
-- and cmd expands %VAR% for the whole block before any of it runs. With plain
-- setlocal, both redirections resolve to an empty filename, so the resolve
-- writes nowhere, BUTTONS_EXE stays empty, and the gadget fails with "buttons
-- executable not found:" and no path. Only the !VAR! form reads the value the
-- preceding line just assigned.
renderOnepushBat :: FilePath -> FilePath -> String -> String
renderOnepushBat runtimeRelative authRelative gadget =
  unlines
    [ "@echo off",
      "setlocal EnableExtensions EnableDelayedExpansion",
      "set \"ROOT=%~dp0.\"",
      "set \"RUNTIME_EXE=%ROOT%\\" ++ runtimeRelative ++ "\"",
      "set \"GADGETS_FILE=%ROOT%\\" ++ authRelative ++ "\"",
      "set \"GADGET_NAME=" ++ gadget ++ "\"",
      "",
      "set \"INSTALL_ONLY=0\"",
      "set \"BUTTONS_EXE=\"",
      "",
      ":parse_args",
      "if \"%~1\"==\"\" goto args_done",
      "if \"%~1\"==\"--install-only\" (",
      "    set \"INSTALL_ONLY=1\"",
      "    shift",
      "    goto parse_args",
      ")",
      "if \"%~1\"==\"--buttons\" (",
      "  if \"%~2\"==\"\" (",
      "    echo missing value for --buttons",
      "    exit /b 1",
      "  )",
      "  set \"BUTTONS_EXE=%~2\"",
      "  shift",
      "  shift",
      "  goto parse_args",
      ")",
      "echo unsupported option: %~1",
      "echo allowed options are --install-only and --buttons ^<path^>",
      "exit /b 1",
      "",
      ":args_done",
      "rem Refresh validates existing aggregates as well as creating missing ones.",
      "\"%RUNTIME_EXE%\" refresh-gadget-lifecycle \"%GADGETS_FILE%\" \"%GADGET_NAME%\"",
      "if errorlevel 1 exit /b !ERRORLEVEL!",
      "",
      "if \"%BUTTONS_EXE%\"==\"\" (",
      "  set \"RESOLVE_FILE=%TEMP%\\gizmo-buttons-%RANDOM%.txt\"",
      "  \"%RUNTIME_EXE%\" resolve-program-path \"%GADGETS_FILE%\" \"%GADGET_NAME%\" buttons > \"!RESOLVE_FILE!\"",
      "  if errorlevel 1 exit /b !ERRORLEVEL!",
      "  set /p BUTTONS_EXE=<\"!RESOLVE_FILE!\"",
      "  del \"!RESOLVE_FILE!\" >nul 2>nul",
      ")",
      "if not exist \"%BUTTONS_EXE%\" (",
      "  echo buttons executable not found: %BUTTONS_EXE%",
      "  exit /b 1",
      ")",
      "",
      "\"%BUTTONS_EXE%\" \"%ROOT%\\.build\\build.buttons\"",
      "if errorlevel 1 exit /b %ERRORLEVEL%",
      "",
      "\"%BUTTONS_EXE%\" \"%ROOT%\\.install\\install.buttons\"",
      "if errorlevel 1 exit /b %ERRORLEVEL%",
      "",
      "if \"%INSTALL_ONLY%\"==\"1\" exit /b 0",
      "",
      "\"%BUTTONS_EXE%\" \"%ROOT%\\.test\\test.buttons\"",
      "if errorlevel 1 exit /b %ERRORLEVEL%",
      "",
      "exit /b %ERRORLEVEL%"
    ]

renderOnepushSh :: FilePath -> FilePath -> String -> String
renderOnepushSh runtimeRelative authRelative gadget =
  unlines
    [ "#!/usr/bin/env sh",
      "set -eu",
      "ROOT=$(CDPATH= cd -- \"$(dirname -- \"$0\")\" && pwd)",
      "RUNTIME_EXE=\"$ROOT/" ++ toPosixPath runtimeRelative ++ "\"",
      "GADGETS_FILE=\"$ROOT/" ++ toPosixPath authRelative ++ "\"",
      "GADGET_NAME=" ++ quoteSh gadget,
      "INSTALL_ONLY=0",
      "BUTTONS_EXE=\"\"",
      "while [ \"$#\" -gt 0 ]; do",
      "  case \"$1\" in",
      "    --install-only) INSTALL_ONLY=1; shift ;;",
      "    --buttons) BUTTONS_EXE=\"$2\"; shift 2 ;;",
      "    *) echo \"unsupported option: $1\"; exit 1 ;;",
      "  esac",
      "done",
      "# Refresh validates existing aggregates as well as creating missing ones.",
      "\"$RUNTIME_EXE\" refresh-gadget-lifecycle \"$GADGETS_FILE\" \"$GADGET_NAME\"",
      "if [ -z \"$BUTTONS_EXE\" ]; then",
      "  BUTTONS_EXE=$(\"$RUNTIME_EXE\" resolve-program-path \"$GADGETS_FILE\" \"$GADGET_NAME\" buttons)",
      "fi",
      "\"$BUTTONS_EXE\" \"$ROOT/.build/build.buttons\"",
      "\"$BUTTONS_EXE\" \"$ROOT/.install/install.buttons\"",
      "if [ \"$INSTALL_ONLY\" = \"1\" ]; then exit 0; fi",
      "\"$BUTTONS_EXE\" \"$ROOT/.test/test.buttons\""
    ]

quoteSh :: String -> String
quoteSh value =
  "'" ++ concatMap escape value ++ "'"
  where
    escape '\'' = "'\\''"
    escape c = [c]

writeDefinitiveCabal :: FilePath -> String -> IO String
writeDefinitiveCabal file gadget = do
  plan <- loadPlan file gadget
  let out = gadgetCabalProject (planConsumer plan)
  rendered <- renderRewrittenEffectiveCabal out plan
  createDirectoryIfMissing True (takeDirectory out)
  writeFile out rendered
  pure ("wrote " ++ out ++ "\n")

validateSimpleName :: String -> String -> IO ()
validateSimpleName label value =
  unless (not (null value) && all valid value) $
    fail ("invalid " ++ label ++ " name: " ++ value)
  where
    valid c = c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9'] || c `elem` ("._-" :: String)

whenExists :: Bool -> String -> IO ()
whenExists True msg = fail msg
whenExists False _ = pure ()

trimLine :: String -> String
trimLine = reverse . dropWhile (`elem` ['\n', '\r', ' ', '\t']) . reverse

-- Every path in a Gizmo is derived from the authority file's location, so the
-- authority is made absolute once, here, before anything is derived from it.
-- A relative authority previously produced paths that were valid only while the
-- process cwd happened to match the caller's, which broke as soon as an endpoint
-- switched cwd to a gadget root, and produced doubled gizmo directories in the
-- install-freshness report.
load :: FilePath -> IO Gizmo
load file = makeAbsolute file >>= loadWithStack []

loadWithStack :: [FilePath] -> FilePath -> IO Gizmo
loadWithStack stack file = do
  current <- normalizeForCompare file
  when (current `elem` stack) $
    fail ("use-gizmo import cycle: " ++ renderImportCycle (current : stack))
  parsed <- Parser.parseGizmoFile file
  case parsed of
    Left e -> fail (Parser.renderParseError e)
    Right g -> loadImportedGizmos (current : stack) g

loadImportedGizmos :: [FilePath] -> Gizmo -> IO Gizmo
loadImportedGizmos stack g =
  foldM (mergeImport stack) g (M.toList (gizmoImports g))

mergeImport :: [FilePath] -> Gizmo -> (String, FilePath) -> IO Gizmo
mergeImport stack acc (alias, file) = do
  imported <- loadWithStack stack file
  let qualified = M.mapKeys (qualifyGadget alias) (localGadgetsOnly imported)
  pure acc {gizmoGadgets = M.union (gizmoGadgets acc) qualified}

renderImportCycle :: [FilePath] -> String
renderImportCycle paths = unwords (reverse paths)

localGadgetsOnly :: Gizmo -> M.Map GadgetName Gadget
localGadgetsOnly g =
  M.filterWithKey (\name _ -> not (isQualifiedGadgetName name)) (gizmoGadgets g)

isQualifiedGadgetName :: GadgetName -> Bool
isQualifiedGadgetName name = ':' `elem` unGadgetName name

qualifyGadget :: String -> GadgetName -> GadgetName
qualifyGadget alias name = GadgetName (alias ++ ":" ++ unGadgetName name)

loadPlan :: FilePath -> String -> IO JunctionPlan
loadPlan file gadget = do
  g <- load file
  case junctionPlanFor g (GadgetName gadget) of
    Left e -> fail e
    Right p -> pure p

-- Target a gadget endpoint through the gate: set cwd to the gadget root and call
-- its <endpoint>.{bat,sh} in place. onepush/installer/uninstaller are all reached
-- this way; the gate does not route the gadget's internal tools.
runGadgetEndpoint :: String -> FilePath -> String -> [String] -> IO String
runGadgetEndpoint endpoint file gadget args = do
  validateEndpoint endpoint
  g <- load file
  resolved <- either fail pure (lookupGadget (GadgetName gadget) g)
  runGadgetEndpointScript endpoint resolved args
  if endpoint == "installer"
    then enforceInstallFreshness file g resolved args True
    else pure ""

runGadgetEndpointScript :: String -> Gadget -> [String] -> IO ()
runGadgetEndpointScript endpoint gadget args = do
  located <- locateEndpoint endpoint gadget >>= either fail pure
  case onepushResolved located of
    Nothing ->
      fail
        ( "no "
            ++ endpoint
            ++ " script for gadget "
            ++ unGadgetName (gadgetName gadget)
            ++ " at "
            ++ onepushGadgetRoot located
        )
    Just script -> do
      code <- runGadgetScript script (onepushGadgetRoot located) args
      case code of
        ExitSuccess -> pure ()
        ExitFailure n ->
          fail
            ( endpoint
                ++ " for "
                ++ unGadgetName (gadgetName gadget)
                ++ " exited with code "
                ++ show n
            )

runGadgetEndpointWithButtons :: FilePath -> String -> [String] -> IO String
runGadgetEndpointWithButtons file gadget args = do
  g <- load file
  resolved <- either fail pure (lookupGadget (GadgetName gadget) g)
  runGadgetOnepush file g resolved args
  refreshed <- load file
  refreshedGadget <- either fail pure (lookupGadget (GadgetName gadget) refreshed)
  enforceInstallFreshness file refreshed refreshedGadget args True

runGadgetOnepush :: FilePath -> Gizmo -> Gadget -> [String] -> IO ()
runGadgetOnepush file g gadget args = do
  let name = unGadgetName (gadgetName gadget)
  let installOnly = "--install-only" `elem` args
  wiresRoot <- regenerateGadgetLifecycle g gadget name file (gadgetRoot gadget) installOnly
  refreshed <- load file
  refreshedGadget <- either fail pure (lookupGadget (GadgetName name) refreshed)
  located <- locateEndpoint "onepush" refreshedGadget >>= either fail pure
  case onepushResolved located of
    Nothing -> fail ("no onepush script for gadget " ++ name ++ " at " ++ onepushGadgetRoot located)
    Just script -> do
      buttonsArgs <- resolvedButtonsArgs refreshed (gadgetName refreshedGadget)
      absoluteScript <- makeAbsolute script
      absoluteRoot <- makeAbsolute (onepushGadgetRoot located)
      code <- runGadgetScript absoluteScript absoluteRoot (buttonsArgs ++ args)
      case code of
        ExitSuccess -> pure ()
        ExitFailure n -> fail ("onepush for " ++ name ++ " exited with code " ++ show n)

checkInstallFreshnessReport :: FilePath -> String -> IO String
checkInstallFreshnessReport file gadget = do
  g <- load file
  resolved <- either fail pure (lookupGadget (GadgetName gadget) g)
  result <- checkInstallFreshness g resolved
  pure (renderInstallFreshness result ++ "\n")

checkBinFreshnessReport :: FilePath -> String -> String -> IO String
checkBinFreshnessReport file gadget exe = do
  g <- load file
  resolved <- either fail pure (lookupGadget (GadgetName gadget) g)
  result <- checkBinFreshness g resolved exe
  if binNeedsRefresh result
    then fail (renderBinFreshnessLine result)
    else pure (exe ++ ": fresh\n")

enforceInstallFreshness :: FilePath -> Gizmo -> Gadget -> [String] -> Bool -> IO String
enforceInstallFreshness _ _ _ _ False = pure ""
enforceInstallFreshness file g gadget args True = do
  result <- checkInstallFreshness g gadget
  if freshnessNeedsRefresh result
    then freshenStaleInstall file g gadget args result
    else pure ""

freshenStaleInstall :: FilePath -> Gizmo -> Gadget -> [String] -> FreshnessResult -> IO String
freshenStaleInstall file g gadget args stale = do
  let name = unGadgetName (gadgetName gadget)
  removeStaleArtifacts stale
  located <- locateEndpoint "installer" gadget
  let hasInstaller = case located of
        Right loc -> onepushResolved loc /= Nothing
        Left _ -> False
  if hasInstaller
    then runGadgetEndpointScript "installer" gadget []
    else runGadgetOnepush file g gadget args
  after <- checkInstallFreshness g gadget
  if freshnessNeedsRefresh after
    then fail (renderInstallFreshness after)
    else pure ("install freshness: refreshed stale artefacts for " ++ name ++ "\n")

resolvedButtonsArgs :: Gizmo -> GadgetName -> IO [String]
resolvedButtonsArgs g gadget = do
  resolved <- resolveProgram g gadget (ExeName "buttons")
  case resolved of
    Right resolution -> do
      absolute <- makeAbsolute (resolvedPath resolution)
      pure ["--buttons", absolute]
    Left _ -> pure []

validateEndpoint :: String -> IO ()
validateEndpoint endpoint =
  if endpoint `elem` gadgetEndpoints
    then pure ()
    else fail ("unknown gadget endpoint: " ++ endpoint ++ " (known: " ++ unwords gadgetEndpoints ++ ")")

loadContext :: FilePath -> String -> IO Context.GadgetContext
loadContext file gadget = do
  g <- load file
  case Context.buildGadgetContext g (GadgetName gadget) of
    Left e -> fail e
    Right c -> pure c

renderEffectiveCabal :: FilePath -> String -> IO String
renderEffectiveCabal file gadget = do
  plan <- loadPlan file gadget
  baseText <- readIfExists (gadgetCabalProject (planConsumer plan))
  renderEffectiveCabalForOutput (gadgetCabalProject (planConsumer plan)) baseText plan

ensureDefinitiveCabalTarget :: JunctionPlan -> FilePath -> IO ()
ensureDefinitiveCabalTarget plan requested = do
  requested' <- normalizeForCompare requested
  declared <- normalizeForCompare (gadgetCabalProject (planConsumer plan))
  unless (requested' == declared) $
    fail
      ( "refusing to write non-definitive cabal.project: "
          ++ requested
          ++ "\ndefinitive cabal.project is: "
          ++ gadgetCabalProject (planConsumer plan)
      )

-- After a gadget moves, its cabal.project still lists junction package paths relative
-- to the old home. Validate only the owned-package stub, then regenerate foreign
-- entries from the current junction plan.
renderRewrittenEffectiveCabal :: FilePath -> JunctionPlan -> IO String
renderRewrittenEffectiveCabal out plan = do
  baseText <- readIfExists out
  ownedBase <- renderOwnedBaseCabal out plan baseText
  findings <- unauthorizedPackageEntries out plan ownedBase
  if null findings
    then pure ()
    else fail (unlines ("refusing to preserve unauthorized cabal package entries:" : findings))
  renderEffectiveCabalForOutput out ownedBase plan

renderEffectiveCabalForOutput :: FilePath -> String -> JunctionPlan -> IO String
renderEffectiveCabalForOutput output baseText plan = do
  outputDir <- normalizeForCompare (takeDirectory output)
  relativeLibraries <-
    mapM
      ( \path -> do
          absolute <- normalizeForCompare path
          pure (normalise (relativePathFrom outputDir absolute))
      )
      (planLibraryPaths plan)
  let relativePlan = plan {planLibraryPaths = relativeLibraries}
  pure (renderEffectiveCabalProjectForOutput output baseText relativePlan)

renderOwnedBaseCabal :: FilePath -> JunctionPlan -> String -> IO String
renderOwnedBaseCabal cabal plan text = do
  consumerRoot <- normalizeForCompare (gadgetRoot (planConsumer plan))
  let cabalDir = takeDirectory cabal
      entries = packagePathsFromCabalProject text
  owned <-
    fmap (map fst . filter snd) $
      mapM
        ( \entry -> do
            (_, resolved) <- normalizeEntry cabalDir entry
            pure (entry, isInside consumerRoot resolved)
        )
        entries
  pure (unlines ("packages:" : map ("  " ++) owned))

validateEffectiveCabal :: FilePath -> String -> FilePath -> IO String
validateEffectiveCabal file gadget cabal = do
  plan <- loadPlan file gadget
  text <- readIfExists cabal
  findings <- unauthorizedPackageEntries cabal plan text
  if null findings
    then pure "cabal junction check ok\n"
    else fail (unlines ("unauthorized cabal package entries:" : findings))

unauthorizedPackageEntries :: FilePath -> JunctionPlan -> String -> IO [String]
unauthorizedPackageEntries cabal plan text = do
  consumerRoot <- normalizeForCompare (gadgetRoot (planConsumer plan))
  allowed <- mapM normalizeForCompare (planLibraryPaths plan)
  let cabalDir = takeDirectory cabal
  entries <- mapM (normalizeEntry cabalDir) (packagePathsFromCabalProject text)
  pure
    [ original ++ " (resolved as " ++ resolved ++ ")"
      | (original, resolved) <- entries,
        not (isInside consumerRoot resolved || resolved `elem` allowed)
    ]

normalizeEntry :: FilePath -> FilePath -> IO (FilePath, FilePath)
normalizeEntry cabalDir entry = do
  let raw = if isRelative entry then cabalDir </> entry else entry
  resolved <- normalizeForCompare raw
  pure (entry, resolved)

normalizeForCompare :: FilePath -> IO FilePath
normalizeForCompare path = normalise <$> makeAbsolute path

isInside :: FilePath -> FilePath -> Bool
isInside root path =
  path == root || (root ++ "\\") `prefixOf` path || (root ++ "/") `prefixOf` path

prefixOf :: String -> String -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (x : xs) (y : ys) = x == y && prefixOf xs ys

relativePathFrom :: FilePath -> FilePath -> FilePath
relativePathFrom base target =
  case dropCommon (splitDirectories (normalise base)) (splitDirectories (normalise target)) of
    Nothing -> target
    Just (baseRest, targetRest) -> joinPath (replicate (length baseRest) ".." ++ targetRest)

dropCommon :: [FilePath] -> [FilePath] -> Maybe ([FilePath], [FilePath])
dropCommon [] ys = Just ([], ys)
dropCommon xs [] = Just (xs, [])
dropCommon xs@(x : xt) ys@(y : yt)
  | lowerPath x == lowerPath y = dropCommon xt yt
  | isDrivePart x || isDrivePart y = Nothing
  | otherwise = Just (xs, ys)

lowerPath :: FilePath -> FilePath
lowerPath = map toLower

isDrivePart :: FilePath -> Bool
isDrivePart (_ : ':' : _) = True
isDrivePart _ = False

describeGizmo :: Gizmo -> String
describeGizmo g = unlines $ concat
  [ ["gizmo: " ++ unGizmoName (gizmoName g)],
    ["root: " ++ gizmoRoot g],
    ["imports:"],
    map describeImport (M.toList (gizmoImports g)),
    ["gadgets:"],
    map describeGadget (M.elems (gizmoGadgets g)),
    ["junctions:"],
    map describeJunction (gizmoJunctions g)
  ]

describeImport :: (String, FilePath) -> String
describeImport (alias, file) =
  "  - " ++ alias ++ " path=" ++ file

describeGadget :: Gadget -> String
describeGadget g =
  "  - " ++ unGadgetName (gadgetName g)
    ++ " root=" ++ gadgetRoot g
    ++ " cabal=" ++ gadgetCabalProject g
    ++ " libs=" ++ show (map (unPackageName . exposedPackageName) (gadgetExposedPackages g))
    ++ " programs=" ++ show (map (unExeName . exposedBinName) (gadgetExposedBins g))

describeJunction :: Junction -> String
describeJunction j =
  "  - " ++ unGadgetName (junctionConsumer j)
    ++ " sees " ++ unGadgetName (junctionProvider j)
    ++ " libs=" ++ show (map unPackageName (junctionLibraries j))
    ++ " programs=" ++ show (map unExeName (junctionBins j))

renderFullPlan :: JunctionPlan -> String
renderFullPlan plan = renderCabalProjectPatchPlan plan ++ renderBinPlan plan

checkGizmo :: Gizmo -> IO String
checkGizmo g = do
  gadgetFindings <- mapM (checkGadget (gizmoRoot g)) (M.elems (localGadgetsOnly g))
  cabalFindings <- mapM (checkGadgetCabalVisibility g) (M.elems (localGadgetsOnly g))
  driftFindings <- mapM (checkGeneratedDrift g) (M.elems (localGadgetsOnly g))
  claimFindings <- mapM (checkClaimsAgainstDisk g) (M.elems (localGadgetsOnly g))
  escapeFindings <- mapM (checkNoEscapingAbsolutePaths g) (M.elems (localGadgetsOnly g))
  let missing =
        concat gadgetFindings
          ++ concat cabalFindings
          ++ concat driftFindings
          ++ concat claimFindings
          ++ concat escapeFindings
          ++ checkBootstrapTierOrder g
          ++ concatMap (checkJunction g) (gizmoJunctions g)
  if null missing
    then pure "gizmo check ok\n"
    else fail (unlines ("gizmo check findings:" : missing))

-- * Generated artefacts
--
-- $generated
--
-- A generated artefact is a function of its inputs, so the gate can re-render it
-- and compare. Anything that differs was hand edited or is stale; anything
-- absent was never generated. Both are drift, and neither may be silent.
--
-- This generalises the gate that already existed for cogs. That one covered a
-- single artefact and returned nothing at all when the file was missing, which
-- is why an ungenerated cog survived until the first cold build. Absence is a
-- finding here.

-- | A generated file paired with the render of what it should contain.
--
-- 'artifactRender' yields Nothing when the artefact does not apply to this
-- gadget -- a package with no executables has no deploy script -- as distinct
-- from applying and being absent, which is drift.
data GeneratedArtifact = GeneratedArtifact
  { artifactLabel :: String,
    artifactPath :: FilePath,
    artifactRender :: IO (Maybe String)
  }

-- | Every generated artefact of a gadget, with the generator that owns it.
--
-- The registry that already listed these names existed only to exclude them from
-- copies. Carrying the renderer alongside the name is what makes them checkable
-- rather than merely skippable.
generatedArtifactsFor :: Gizmo -> Gadget -> IO [GeneratedArtifact]
generatedArtifactsFor g gadget = do
  let root = gadgetRoot gadget
  packageRoots <- inferEstablishPackageRoots root
  let deployArtifacts =
        [ GeneratedArtifact
            { artifactLabel = "deploy-to-" ++ tier ++ ".bat for " ++ takeFileName packageRoot,
              artifactPath = packageRoot </> "deploy-to-" ++ tier ++ ".bat",
              artifactRender = do
                exes <- packageExecutables packageRoot
                if null exes
                  then pure Nothing
                  else
                    pure
                      ( Just
                          ( renderDeployScript
                              (takeDirectory (gizmoRoot g))
                              packageRoot
                              destination
                              exes
                              tier
                          )
                      )
            }
          | packageRoot <- packageRoots,
            (tier, destination) <-
              [ ("top", root </> "bin"),
                ("projects", root </> "projects" </> "bin")
              ]
        ]
  pure
    ( [ GeneratedArtifact
          { artifactLabel = "onepush.bat",
            artifactPath = root </> "onepush.bat",
            artifactRender = renderOnepushFor g gadget renderOnepushBat
          },
        GeneratedArtifact
          { artifactLabel = "onepush.sh",
            artifactPath = root </> "onepush.sh",
            artifactRender = renderOnepushFor g gadget renderOnepushSh
          },
        GeneratedArtifact
          { artifactLabel = "uninstaller.bat",
            artifactPath = root </> "uninstaller.bat",
            artifactRender = renderUninstallerFor g gadget renderUninstallerBat
          },
        GeneratedArtifact
          { artifactLabel = "uninstaller.sh",
            artifactPath = root </> "uninstaller.sh",
            artifactRender = renderUninstallerFor g gadget renderUninstallerSh
          },
        GeneratedArtifact
          { artifactLabel = "junction cabal.project",
            artifactPath = gadgetCabalProject gadget,
            artifactRender =
              case junctionPlanFor g (gadgetName gadget) of
                Left _ -> pure Nothing
                Right plan ->
                  Just <$> renderRewrittenEffectiveCabal (gadgetCabalProject gadget) plan
          }
      ]
        ++ deployArtifacts
    )

renderOnepushFor ::
  Gizmo ->
  Gadget ->
  (FilePath -> FilePath -> String -> String) ->
  IO (Maybe String)
renderOnepushFor g gadget render = do
  resolved <- resolveProgram g (gadgetName gadget) (ExeName "gizmo-runtime")
  case resolved of
    Left _ -> pure Nothing
    Right runtime -> do
      runtimeExe <- makeAbsolute (resolvedPath runtime)
      authPath <- makeAbsolute (gizmoFile g)
      pure (Just (render runtimeExe authPath (unGadgetName (gadgetName gadget))))

renderUninstallerFor ::
  Gizmo ->
  Gadget ->
  (FilePath -> FilePath -> String -> String) ->
  IO (Maybe String)
renderUninstallerFor g gadget render = do
  resolved <- resolveProgram g (gadgetName gadget) (ExeName "gizmo-runtime")
  case resolved of
    Left _ -> pure Nothing
    Right runtime -> do
      rootPath <- makeAbsolute (gadgetRoot gadget)
      runtimePath <- makeAbsolute (resolvedPath runtime)
      authPath <- makeAbsolute (gizmoFile g)
      let runtimeRelative = normalise (relativePathFrom rootPath runtimePath)
          authRelative = normalise (relativePathFrom rootPath authPath)
      if isAbsolute runtimeRelative || isAbsolute authRelative
        then fail ("generated uninstaller cannot escape its collection: " ++ rootPath)
        else pure (Just (render runtimeRelative authRelative (unGadgetName (gadgetName gadget))))

-- | Re-render every generated artefact and compare. Missing is drift; differing
-- is drift.
checkGeneratedDrift :: Gizmo -> Gadget -> IO [String]
checkGeneratedDrift g gadget = do
  artifacts <- generatedArtifactsFor g gadget
  concat <$> mapM inspect artifacts
  where
    label = unGadgetName (gadgetName gadget)
    inspect artifact = do
      rendered <- artifactRender artifact
      case rendered of
        Nothing -> pure []
        Just expected -> do
          exists <- doesFileExist (artifactPath artifact)
          if not exists
            then
              pure
                [ label
                    ++ ": generated artefact was never written: "
                    ++ artifactLabel artifact
                    ++ " ("
                    ++ artifactPath artifact
                    ++ ")"
                ]
            else do
              actual <- readFile' (artifactPath artifact)
              pure
                [ label
                    ++ ": generated artefact differs from its render (hand edited or stale): "
                    ++ artifactLabel artifact
                    ++ " ("
                    ++ artifactPath artifact
                    ++ "); regenerate with refresh-gadget-lifecycle"
                  | comparableLines actual /= comparableLines expected
                ]

-- | Compare ignoring line-ending form and trailing blank lines, so a checkout
-- that differs only in how lines end is not reported as drift.
comparableLines :: String -> [String]
comparableLines =
  dropWhileEnd null . map (dropWhileEnd (== '\r')) . lines

-- * Declarations
--
-- $claims
--
-- A declaration is a claim about the tree. Unverified, it silently diverges: a
-- wire.project that omitted a package meant the generator faithfully wrote a
-- project file without it, and a cabal that exposed three of sixteen modules
-- meant thirteen were never compiled. Both were invisible until a cold build.

-- | Declared packages must be the packages that exist, and a declared test main
-- must exist on disk.
checkClaimsAgainstDisk :: Gizmo -> Gadget -> IO [String]
checkClaimsAgainstDisk _g gadget = do
  let root = gadgetRoot gadget
  declared <- readWireProjectPackageRoots root
  discovered <- discoverCabalPackageRoots (root </> "projects")
  declaredCanon <- mapM canonicalOrSelf declared
  discoveredCanon <- mapM canonicalOrSelf discovered
  let missingFromDeclaration =
        [ label
            ++ ": package exists but is not declared in projects/wire.project: "
            ++ p
          | (p, canon) <- zip discovered discoveredCanon,
            not (null declaredCanon),
            canon `notElem` declaredCanon
        ]
      declaredButAbsent =
        [ label ++ ": projects/wire.project declares a package that does not exist: " ++ p
          | (p, canon) <- zip declared declaredCanon,
            canon `notElem` discoveredCanon
        ]
  mainFindings <- concat <$> mapM (checkDeclaredTestMain label) discovered
  pure (missingFromDeclaration ++ declaredButAbsent ++ mainFindings)
  where
    label = unGadgetName (gadgetName gadget)

canonicalOrSelf :: FilePath -> IO FilePath
canonicalOrSelf p = do
  exists <- doesDirectoryExist p
  if exists then canonicalizePath p else pure (normalise p)

-- | Package roots under a projects tree: any directory holding a .cabal file.
discoverCabalPackageRoots :: FilePath -> IO [FilePath]
discoverCabalPackageRoots base = do
  exists <- doesDirectoryExist base
  if not exists then pure [] else go base
  where
    go dir = do
      entries <- listDirectory dir
      let visible = [e | e <- entries, e `notElem` generatedLifecycleNames]
      cabals <- findImmediateExtensionFiles dir ".cabal"
      subdirs <- filterM (doesDirectoryExist . (dir </>)) visible
      nested <- concat <$> mapM (go . (dir </>)) subdirs
      pure ([dir | not (null cabals)] ++ nested)

-- | A test-suite that names a main module must have that file.
checkDeclaredTestMain :: String -> FilePath -> IO [String]
checkDeclaredTestMain label packageRoot = do
  cabals <- findImmediateExtensionFiles packageRoot ".cabal"
  case cabals of
    [] -> pure []
    (path : _) -> do
      text <- readFile' path
      let entries = declaredTestMains (lines text)
      concat <$> mapM check entries
  where
    check (mainIs, sourceDir) = do
      let candidate = packageRoot </> sourceDir </> mainIs
      exists <- doesFileExist candidate
      pure
        [ label
            ++ ": test-suite declares main-is "
            ++ mainIs
            ++ " but "
            ++ candidate
            ++ " does not exist"
          | not exists
        ]

-- | Pull (main-is, hs-source-dirs) out of test-suite stanzas. Both the
-- @key: value@ and the @key:@ / indented-value layouts are used in this tree.
declaredTestMains :: [String] -> [(String, FilePath)]
declaredTestMains rows = go rows Nothing Nothing Nothing
  where
    go [] _ _ _ = []
    go (row : rest) inSuite mainIs sourceDir =
      case words (trimLine row) of
        ("test-suite" : _) -> flush inSuite mainIs sourceDir ++ go rest (Just ()) Nothing Nothing
        ("library" : _) -> flush inSuite mainIs sourceDir ++ go rest Nothing Nothing Nothing
        ("executable" : _) -> flush inSuite mainIs sourceDir ++ go rest Nothing Nothing Nothing
        ("main-is:" : value : _) -> go rest inSuite (Just value) sourceDir
        ["main-is:"] -> go rest inSuite (nextValue rest) sourceDir
        ("hs-source-dirs:" : value : _) -> go rest inSuite mainIs (Just value)
        ["hs-source-dirs:"] -> go rest inSuite mainIs (nextValue rest)
        _ -> go rest inSuite mainIs sourceDir
    flush (Just ()) (Just m) (Just d) = [(m, d)]
    flush _ _ _ = []
    nextValue (r : _) = case words (trimLine r) of
      (v : _) -> Just v
      [] -> Nothing
    nextValue [] = Nothing

-- * Relocation
--
-- $relocation
--
-- A generated artefact that hardcodes a path outside its own collection is not
-- relocatable: copy the collection and it silently drives the tree it came from.
-- This was found four separate times by hand -- in onepush endpoints, in phase
-- manifests, in package cabal.project files and in an interface config -- which
-- is three times more than a predicate costs.

-- | No generated file may name an absolute path outside this collection.
checkNoEscapingAbsolutePaths :: Gizmo -> Gadget -> IO [String]
checkNoEscapingAbsolutePaths g gadget = do
  collectionRoot <- canonicalOrSelf (takeDirectory (gizmoRoot g))
  candidates <- relocationSensitiveFiles (gadgetRoot gadget)
  concat <$> mapM (inspect collectionRoot) candidates
  where
    label = unGadgetName (gadgetName gadget)
    inspect collectionRoot path = do
      exists <- doesFileExist path
      if not exists
        then pure []
        else do
          text <- readFile' path
          pure
            [ label
                ++ ": generated file hardcodes a path outside this collection: "
                ++ path
                ++ " -> "
                ++ escaped
                ++ "; regenerate so it is relocatable"
              | escaped <- take 1 (escapingPaths collectionRoot text)
            ]

-- | Files whose content is generated and therefore must stay relocatable.
relocationSensitiveFiles :: FilePath -> IO [FilePath]
relocationSensitiveFiles root = do
  packageRoots <- inferEstablishPackageRoots root
  phaseFiles <- concat <$> mapM (phaseSequenceFiles root) (map snd phaseSequenceRelPaths)
  pure
    ( [ root </> "onepush.bat",
        root </> "onepush.sh",
        root </> "uninstaller.bat",
        root </> "uninstaller.sh"
      ]
        ++ phaseFiles
        ++ [p </> "cabal.project" | p <- packageRoots]
        ++ concat
          [ [p </> "deploy-to-top.bat", p </> "deploy-to-projects.bat"]
            | p <- packageRoots
          ]
    )

phaseSequenceFiles :: FilePath -> FilePath -> IO [FilePath]
phaseSequenceFiles root rel = do
  let path = root </> rel
  exists <- doesFileExist path
  pure [path | exists]

-- | Absolute paths in the text that do not live under the collection root.
escapingPaths :: FilePath -> String -> [String]
escapingPaths collectionRoot text =
  [ token
    | token <- concatMap tokens (lines text),
      looksAbsolute token,
      not (underRoot token)
  ]
  where
    tokens = words . map (\c -> if c `elem` ("\"'=;," :: String) then ' ' else c)
    looksAbsolute t = case t of
      (drive : ':' : sep : _) -> isAlpha drive && (sep == '\\' || sep == '/')
      _ -> False
    underRoot t = comparablePath collectionRoot `isPrefixOf` comparablePath t

comparablePath :: FilePath -> String
comparablePath = map (\c -> if c == '/' then '\\' else toLower c)

-- | Install order must follow junction direction.
--
-- A junction is a build-order edge: the consumer needs the provider to exist
-- first. The collection installer establishes the declared bootstrap gadgets up
-- front and only then sweeps the rest, so a bootstrap gadget junctioning to a
-- swept one inverts that -- the provider is built after its consumer.
--
-- Such a junction can appear to work when the dependency is library-only,
-- because cabal pulls the provider's sources into the consumer's own build plan
-- and repairs the order silently. That is exactly why it is checked here instead
-- of being left to a build that succeeds by accident.
--
-- Collections that declare no bootstrap gadgets have no tier ordering to
-- violate, so the check stays quiet rather than inventing one.
checkBootstrapTierOrder :: Gizmo -> [String]
checkBootstrapTierOrder g
  | null bootstrap = []
  | otherwise = concatMap inspect (gizmoJunctions g)
  where
    bootstrap = gizmoBootstrap g
    -- Cross-gizmo providers belong to another collection's install order.
    inspect j
      | isQualifiedGadgetName (junctionProvider j) = []
      | junctionConsumer j `notElem` bootstrap = []
      | junctionProvider j `elem` bootstrap = []
      | otherwise =
          [ "bootstrap tier violation: "
              ++ unGadgetName (junctionConsumer j)
              ++ " is declared bootstrap but junctions to "
              ++ unGadgetName (junctionProvider j)
              ++ ", which the installer only builds in the later sweep"
          ]

checkGadgetCabalVisibility :: Gizmo -> Gadget -> IO [String]
checkGadgetCabalVisibility g gadget =
  case junctionPlanFor g (gadgetName gadget) of
    Left e -> pure ["cannot plan cabal visibility for " ++ unGadgetName (gadgetName gadget) ++ ": " ++ e]
    Right plan -> do
      text <- readIfExists (gadgetCabalProject gadget)
      findings <- unauthorizedPackageEntries (gadgetCabalProject gadget) plan text
      pure
        [ "unauthorized cabal package entry for "
            ++ unGadgetName (gadgetName gadget)
            ++ ": "
            ++ finding
          | finding <- findings
        ]

checkJunction :: Gizmo -> Junction -> [String]
checkJunction g j =
  case (lookupGadget (junctionConsumer j) g, lookupGadget (junctionProvider j) g) of
    (Left _, _) ->
      ["junction references unknown consumer gadget: " ++ unGadgetName (junctionConsumer j)]
    (_, Left _) ->
      ["junction references unknown provider gadget: " ++ unGadgetName (junctionProvider j)]
    (Right _, Right provider) ->
      [ "junction "
          ++ unGadgetName (junctionConsumer j)
          ++ " -> "
          ++ unGadgetName (junctionProvider j)
          ++ " asks for unexposed package: "
          ++ unPackageName package
        | package <- junctionLibraries j,
          not (hasPackage provider package)
      ]
        ++ [ "junction "
               ++ unGadgetName (junctionConsumer j)
               ++ " -> "
               ++ unGadgetName (junctionProvider j)
               ++ " asks for unexposed program: "
               ++ unExeName exe
             | exe <- junctionBins j,
               not (hasBin provider exe)
           ]

checkGadget :: FilePath -> Gadget -> IO [String]
checkGadget ownerRoot g = do
  rootOk <- doesDirectoryExist (gadgetRoot g)
  cabalOk <- doesFileExist (gadgetCabalProject g)
  ownerRoot' <- normalizeForCompare ownerRoot
  gadgetRoot' <- normalizeForCompare (gadgetRoot g)
  cabalProject' <- normalizeForCompare (gadgetCabalProject g)
  libFindings <- mapM checkPackage (gadgetExposedPackages g)
  binFindings <- mapM checkExposedBin (gadgetExposedBins g)
  pure $ concat
    [ ["gadget root is not a .wires folder: " ++ gadgetRoot g | not (isGadgetRoot (gadgetRoot g))],
      ["gadget root is outside owning gizmo: " ++ gadgetRoot g | not (isInside ownerRoot' gadgetRoot')],
      ["cabal.project is outside gadget root: " ++ gadgetCabalProject g | not (isInside gadgetRoot' cabalProject')],
      ["missing gadget root: " ++ gadgetRoot g | not rootOk],
      ["missing cabal.project: " ++ gadgetCabalProject g | not cabalOk],
      concat libFindings,
      concat binFindings
    ]

checkPackage :: ExposedPackage -> IO [String]
checkPackage p = do
  pathOk <- doesDirectoryExist (exposedPackagePath p)
  cabalOk <- doesAnyFileWithExtension (exposedPackagePath p) ".cabal"
  nutOk <- doesFileExist (exposedPackagePath p ++ "/package.nut")
  garrageOk <- doesFileExist (exposedPackagePath p ++ "/package.garrage")
  pure $
    ["missing exposed package path: " ++ exposedPackagePath p | not pathOk]
      ++ ["exposed package has no .cabal/package.nut/package.garrage marker: " ++ exposedPackagePath p | pathOk && not (cabalOk || nutOk || garrageOk)]

checkExposedBin :: ExposedBin -> IO [String]
checkExposedBin b = do
  pathOk <- doesDirectoryExist (exposedBinPath b)
  exeOk <- doesAnyExpectedExecutable b
  pure $
    ["missing exposed bin surface directory: " ++ exposedBinPath b | not pathOk]
      ++ ["missing expected program in bin surface: " ++ unExeName (exposedBinName b) | pathOk && not exeOk]

readIfExists :: FilePath -> IO String
readIfExists path = do
  exists <- doesFileExist path
  if exists then readFile path else pure ""

doesAnyFileWithExtension :: FilePath -> String -> IO Bool
doesAnyFileWithExtension dir ext = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure False
    else do
      names <- listDirectorySafe dir
      pure (any ((== ext) . takeExtension) names)

doesAnyExpectedExecutable :: ExposedBin -> IO Bool
doesAnyExpectedExecutable b = do
  let dir = exposedBinPath b
      name = unExeName (exposedBinName b)
  exists <- doesDirectoryExist dir
  if not exists
    then pure False
    else do
      names <- listDirectorySafe dir
      pure (any (`elem` names) (expectedProgramNames name))

listDirectorySafe :: FilePath -> IO [FilePath]
listDirectorySafe dir = do
  exists <- doesDirectoryExist dir
  if exists then listDirectory dir else pure []
