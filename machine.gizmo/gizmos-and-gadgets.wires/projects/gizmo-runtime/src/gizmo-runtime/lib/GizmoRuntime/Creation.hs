module GizmoRuntime.Creation where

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
import GizmoRuntime.InstallFreshness
import GizmoRuntime.Programs
import System.Directory
import System.Environment
import System.Exit
import System.IO
import System.FilePath
import qualified ReadWriteAndType as RW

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
  RW.writeFileTextAs auth (agentGizmoAuthority name engine cabalProject)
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
        RW.trimTrailing check,
        RW.trimTrailing validation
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
  RW.writeFileTextAs auth authorityText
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
        RW.trimTrailing check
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
          RW.writeFileTextAs (packageRoot </> "deploy-to-" ++ tier ++ ".bat")
            (renderDeployScript collectionRoot packageRoot destination exes tier)
          RW.writeFileTextAs (packageRoot </> "deploy-to-" ++ tier ++ ".buttons")
            ("deploy-to-" ++ tier ++ ".bat\r\n")

packageExecutables :: FilePath -> IO [String]
packageExecutables packageRoot = do
  cabals <- findImmediateExtensionFiles packageRoot ".cabal"
  case cabals of
    [] -> pure []
    (path : _) -> do
      text <- RW.readFileStrict path
      pure [name | row <- lines text, ("executable" : name : _) <- [words (RW.trimTrailing row)]]

-- | A project file scoped to just what this package needs to build alone.
--
-- Separate from the gadget's junction-planned cabal.project on purpose: this one
-- must work before any gadget tooling exists, which is what a bootstrap is.
writeBootstrapProject :: FilePath -> [FilePath] -> [FilePath] -> IO ()
writeBootstrapProject packageRoot junctionLibs siblings = do
  let others = [p | p <- junctionLibs ++ siblings, normalise p /= normalise packageRoot]
      entries = "." : map (toPosixPath . makeRelative packageRoot) (nub others)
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
        RW.trimTrailing checkResult,
        RW.trimTrailing collectionResult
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
        RW.trimTrailing check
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
      text <- RW.readFileStrict wireProject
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
    unless exists (RW.writeFileTextAs planPath standardButtonsPlan)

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
        ++ [ "junction " ++ gadgetName ++ " " ++ machinePrefix ++ "self libs=folders,read-write-and-type bins=buttons,wires,garrage,gofur,codfish",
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
