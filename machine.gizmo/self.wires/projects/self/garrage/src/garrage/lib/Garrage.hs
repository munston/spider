module Garrage where

import System.FilePath
import System.Directory
import Data.Char
import qualified Data.List as List
import Control.Monad
import System.IO
import ReadWriteAndType.CommandProcessor
import System.Exit
import System.Info

import Folders.Shape
import Folders.StageLine
import qualified Folders.Project as FP
import Folders.Routes
import qualified Garrage.Descriptor as Descriptor
import qualified Garrage.Buttons as GButtons
import qualified Garrage.Verification as Verification
import qualified Garrage.ShortBuildPath as ShortBuildPath
import qualified Buttons as ButtonRecord
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd
 

-- | Create a sample 'hello' project at the given workspace root.
-- The project will be created under root/projects/<projectName>.
createHelloProject :: FilePath -> String -> String -> IO ()
createHelloProject root projectName packageName =
  createProjectFromProjectTree root (mkSampleProjectTree projectName packageName)

-- | Construct a minimal ProjectTree for a hello project.
mkSampleProjectTree :: String -> String -> ProjectTree
mkSampleProjectTree projectName packageName =
  ProjectTree
    { projectTreeName = projectName
    , projectTreePackages = [PackageTree packageName [] samplePackageFiles]
    , projectTreeFolders = []
    , projectTreeFiles = []
    }
  where
    moduleName = FP.projectModuleName packageName
    -- Do not auto-generate a package.garrage inside the package; instead
    -- prefer a project-level descriptor (cabal.project). Generating
    -- package.garrage here produced duplicate/false package prefixes.
    samplePackageFiles =
      [ TypedFile Garrage "package.garrage"
      , TypedFile Plan "buttons.plan"
      , TypedFile Hs ("lib" </> moduleName ++ ".hs")
      ]

-- | Library-only variant: do not generate exe/test/cog runtime test artifacts.
mkSampleLibraryProjectTree :: String -> String -> ProjectTree
mkSampleLibraryProjectTree projectName packageName =
  ProjectTree
    { projectTreeName = projectName
    , projectTreePackages = [PackageTree packageName [] libraryPackageFiles]
    , projectTreeFolders = []
    , projectTreeFiles = []
    }
  where
    -- keep metadata needed for packaging but omit runtime/test code
    moduleName = FP.projectModuleName packageName
    -- Library projects also omit package.garrage to avoid creating
    -- stray package descriptors under `src/<pkg>`.
    libraryPackageFiles =
      [ TypedFile Garrage "package.garrage"
      , TypedFile Plan "buttons.plan"
      , TypedFile Hs ("lib" </> moduleName ++ ".hs")
      ]

-- | Write a ProjectTree into the filesystem. Creates directories and files
-- under root/projects/<projectName> according to the ProjectTree.
createProjectFromProjectTree :: FilePath -> ProjectTree -> IO ()
createProjectFromProjectTree workspaceRoot projectTree = do
  let projectsRoot = workspaceRoot </> "projects"
      projectDir = projectsRoot </> projectTreeName projectTree
      projectName = projectTreeName projectTree
  createDirectoryIfMissing True projectDir
  ensureRootWireMetadata workspaceRoot projectName
  -- write a minimal `cabal.project` so the created project is
  -- recognized as a first-class workspace entry by downstream tools
  -- (allows tools that expect a project-level file to operate).
  let cabalProjectContent = unlines
        [ "-- generated-by: garrage create"
        , "-- External Wires/Gizmos dependencies are supplied by the containing"
        , "-- .gadgets junction context, not by housed ../self paths."
        , "packages:"
        , "  src/" ++ projectName
        ]
  RW.writeFileTextAs (projectDir </> "cabal.project") cabalProjectContent

  -- write any top-level project files (none in the sample)
  forM_ (projectTreeFiles projectTree) $ \tf -> writeTypedFile projectDir "" tf

  -- ensure src/ exists and write packages
  let srcRoot = projectDir </> "src"
  createDirectoryIfMissing True srcRoot
  forM_ (projectTreePackages projectTree) $ \pkg -> do
    writePackageFromPackageTree workspaceRoot srcRoot (projectTreeName projectTree) pkg
    -- Do not copy package-level descriptors from `src/<pkg>` up to the
    -- project root. Copying introduced duplicate descriptors and false
    -- package prefixes; prefer creating a project-level `cabal.project`
    -- (done above) or running an explicit conversion step when needed.

  -- write any extra folders
  forM_ (projectTreeFolders projectTree) $ \ft -> writeFolderTree projectDir ft
  forM_ (projectTreePackages projectTree) $ \pkg ->
    ensureRootProjectEntry workspaceRoot (projectTreeName projectTree) (packageTreeName pkg)

ensureRootWireMetadata :: FilePath -> String -> IO ()
ensureRootWireMetadata workspaceRoot projectName = do
  existing <- fmap concat (mapM (listRootStage workspaceRoot) [".wire", ".gofur", ".garrage"])
  when (null existing) $
    RW.writeFileTextAs (workspaceRoot </> projectName <.> "wire") $
      unlines
        [ "name: " ++ projectName
        , "projects-folder: projects"
        , "bin-folder: bin"
        , "wire-entry: " ++ projectName
        ]

listRootStage :: FilePath -> String -> IO [FilePath]
listRootStage dir extension = do
  exists <- doesDirectoryExist dir
  if not exists
    then return []
    else do
      entries <- listDirectory dir
      return [dir </> entry | entry <- entries, takeExtension entry == extension]

-- | Write a package directory from a PackageTree under a given src root.
writePackageFromPackageTree :: FilePath -> FilePath -> String -> PackageTree -> IO ()
writePackageFromPackageTree _workspaceRoot srcRoot _projectName pkg = do
  let pkgDir = srcRoot </> packageTreeName pkg
  createDirectoryIfMissing True pkgDir

  -- create nested folders inside the package
  forM_ (packageTreeFolders pkg) $ \ft -> writeFolderTree pkgDir ft

  -- write declared files
  forM_ (packageTreeFiles pkg) $ \tf -> writeTypedFile pkgDir (packageTreeName pkg) tf

  return ()

ensureRootProjectEntry :: FilePath -> String -> String -> IO ()
ensureRootProjectEntry workspaceRoot projectName packageName = do
  let packageRelative = projectName ++ "/src/" ++ packageName
  -- Delegate to the canonical registration logic in Folders
  _ <- FP.registerPackage workspaceRoot packageRelative
  return ()

-- | Write a FolderTree into the filesystem under the given base path.
writeFolderTree :: FilePath -> FolderTree -> IO ()
writeFolderTree base tree = do
  let dir = base </> folderTreeName tree
  createDirectoryIfMissing True dir
  forM_ (folderTreeFiles tree) $ \tf -> writeTypedFile dir "" tf
  forM_ (folderTreeFolders tree) $ \child -> writeFolderTree dir child

-- | Create a file for a TypedFile at the requested base directory.
-- The 'owner' parameter may be the package name and is used to fill template contents.
writeTypedFile :: FilePath -> String -> TypedFile -> IO ()
writeTypedFile base owner (TypedFile ftype fpath) = do
  let full = base </> fpath
      dir = takeDirectory full
  createDirectoryIfMissing True dir
  doesExist <- doesFileExist full
  if doesExist
      then return ()
      else RW.writeFileTextAs full (contentFor owner ftype fpath)

-- | Basic templated content for common filetypes in our sample hello project.
contentFor :: String -> Filetype -> FilePath -> String
contentFor owner ftype fpath =
  case ftype of
    Hs -> hsContent owner fpath
    Nut -> nutContent owner
    Garrage -> garrageContent owner
    Bolt -> boltContent owner
    Cog -> cogContent owner
    Cabal -> "-- cabal file\n"
    Txt -> ""
    Md -> ""
    Json -> "{}\n"
    Wire -> ""
    Bat -> ""
    Plan -> buttonsPlanContent
    _ -> ""

buttonsPlanContent :: String
buttonsPlanContent = unlines
  [ "sequence make"
  , "button 01-prepare-verification.button --prepare-verification"
  , "button 02-check.button --check"
  , "button 03-object-check.button --object-check"
  , "button 04-compile-wires.button --compile-wires"
  , "button 05-cast.button --cast"
  , "include install"
  , "include test"
  , "include documentation"
  , "button 09-record-verification.button --record-verification"
  , ""
  , "sequence install"
  , "button install-01-halt-project-bin.button --halt-project-bin"
  , "button install-02-clean-project-bin.button --clean-project-bin"
  , "button install-03-cabal-install.button --cabal-install"
  , "button install-04-record-install.button --record-install"
  , ""
  , "sequence test"
  , "button test-01-test.button --test"
  , "button test-02-record-test.button --record-test"
  , ""
  , "sequence documentation"
  , "button documentation-01-haddock.button --haddock"
  , "button documentation-02-codfish.button --codfish"
  , "button documentation-03-record-documentation.button --record-documentation"
  ]

hsContent :: String -> FilePath -> String
hsContent owner fpath
  | "Main.hs" `List.isSuffixOf` fpath = unlines
      [ "module Main where"
      , "import System.Environment"
      , "import qualified Lib"
      , ""
      , "main :: IO ()"
      , "main = getArgs >>= dispatch . normalizeArgs"
      , ""
      , "normalizeArgs :: [String] -> [String]"
      , "normalizeArgs [single] = words single"
      , "normalizeArgs args = args"
      , ""
      , "dispatch :: [String] -> IO ()"
      , "dispatch (option : args) = Lib.go option args >>= RW.putStrLn >> return ()"
      , "dispatch [] = fail \"missing go option\""
      ]
  | "Test.hs" `List.isSuffixOf` fpath = unlines
      [ "module TestMain where"
      , "import Lib (hello)"
      , "main :: IO ()"
      , "main = RW.putStrLn (\"TEST: \" ++ hello)"
      ]
  | otherwise = -- library module
    let modName = moduleNameFromPath fpath
        precog = "\\s -> \"--list\" `isInfixOf` s"
    in unlines
      [ "module " ++ modName ++ " where"
      , ""
      , "import Folders.Routes"
      , ""
      , "verifiedRoutes :: [VerifiedRoute]"
      , "verifiedRoutes ="
          , "  [ VerifiedRoute { routeOption = \"--list\", routeArgs = [], routePrecog = " ++ show precog ++ " }"
      , "  ]"
      , ""
      , "routeOptouts :: [RouteOptout]"
      , "routeOptouts ="
      , "  []"
      , ""
      , "go :: String -> [String] -> IO String"
          , "go \"--list\" [] = pure (show [\"--list\"])"
          , "go \"--list\" _ = pure \"--list expects no arguments\""
      , "go option _ = pure (\"unknown " ++ owner ++ " option: \" ++ option)"
      ]

moduleNameFromPath :: FilePath -> String
moduleNameFromPath path =
  let base = takeFileName path
      name = List.takeWhile (/= '.') base
  in if name == "Lib" then "Lib" else name

nutContent :: String -> String
nutContent owner =
  let moduleName = FP.projectModuleName owner
  in unlines
    [ "name: " ++ owner
    , "depends:"
    , "  folders"
    , "exposes:" 
    , "  " ++ moduleName
    , "go-is: " ++ moduleName ++ ".go"
    ]

garrageContent :: String -> String
garrageContent owner =
  let moduleName = FP.projectModuleName owner
  in unlines
    [ "name: " ++ owner
    , "depends:"
    , "  folders"
    , "exposes:" 
    , "  " ++ moduleName
    , "garrage-is: " ++ moduleName ++ ".go"
    ]

boltContent :: String -> String
boltContent _ = unlines
  [ "depends:" 
  , "options:" 
  ]

cogContent :: String -> String
cogContent _ = unlines
  [ "test-suite: test"
  , "type: exitcode-stdio-1.0"
  , "main-is: test/Test.hs"
  , "source-dirs: test"
  , "depends:" 
  ]

-- | Convert a package.garrage text into a package.nut text by mapping
-- the `garrage-is:` field to `go-is:` while preserving other fields.
garrageToNut :: String -> String
garrageToNut =
  Descriptor.garrageToNut

-- | Read an existing directory tree into a FolderTree value.
readFolderTree :: FilePath -> IO FolderTree
readFolderTree path = do
  exists <- doesDirectoryExist path
  if not exists
    then return (FolderTree path [] [])
    else do
      entries <- listDirectory path
      let visible = filter (not . List.isPrefixOf ".") entries
      dirs <- filterM' (doesDirectoryExist . (path </>)) visible
      files <- filterM' (doesFileExist . (path </>)) visible
      childTrees <- forM dirs $ \d -> readFolderTree (path </> d)
      typedFiles <- forM files $ \f -> do
        let ft = extToFiletype f
        return (TypedFile ft f)
      return (FolderTree (takeFileName path) childTrees typedFiles)

filterM' :: Monad m => (a -> m Bool) -> [a] -> m [a]
filterM' p xs = foldr step (return []) xs
  where
    step x r = do
      b <- p x
      rs <- r
      return (if b then x:rs else rs)

extToFiletype :: FilePath -> Filetype
extToFiletype f =
  case takeExtension f of
    ".hs" -> Hs
    ".nut" -> Nut
    ".garrage" -> Garrage
    ".bolt" -> Bolt
    ".cog" -> Cog
    ".cabal" -> Cabal
    ".wire" -> Wire
    ".bat" -> Bat
    ".txt" -> Txt
    ".md" -> Md
    ".json" -> Json
    ".plan" -> Plan
    _ -> Txt

-- | Create a library-only hello project.
createHelloLibraryProject :: FilePath -> String -> String -> IO ()
createHelloLibraryProject root projectName packageName =
  createProjectFromProjectTree root (mkSampleLibraryProjectTree projectName packageName)

-- | Canonical project creation wrapper that delegates to the
-- central `folders` backend. This matches the `Wires`-style
-- creation API: `createHelloProject root projectName`.
createProject :: FilePath -> String -> IO String
createProject root projectName =
  createHelloProjectCanonical root projectName

createHelloProjectCanonical :: FilePath -> FilePath -> IO String
createHelloProjectCanonical root projectName = do
  -- Use Garrage's ProjectTree creation so garrage controls the
  -- exact hello-source layout. Delegate to our tree writer.
  createProjectFromProjectTree root (mkSampleProjectTree projectName projectName)
  return ("garrage created project: " ++ projectName)

-- | Unregister and remove a project. Performs conservative checks
-- then delegates to `Folders.removeProject`. This function does not
-- create snapshots; callers must snapshot before calling.
unregisterProject :: FilePath -> String -> IO String
unregisterProject root projectName = do
  -- Simple semantic check: ensure project directory exists
  let projectRoot = root </> "projects" </> projectName
  exists <- doesDirectoryExist projectRoot
  if not exists
    then return ("project not found: " ++ projectRoot)
    else FP.removeProject root projectName

-- | Read a folder tree but filter out runtime/test folders used by Wires
-- (e.g. `exe`, `cog`, `test`) for a gofur-oriented view.
readFolderTreeGofur :: FilePath -> IO FolderTree
readFolderTreeGofur path = do
  tree <- readFolderTree path
  return (filterFolderTree tree)


filterFolderTree :: FolderTree -> FolderTree
filterFolderTree (FolderTree name folders files) =
  let blockedDirs = ["exe", "cog", "test", ".buttons"]
      blockedFiles = ["CogMain.hs"]
      keptFolders = map filterFolderTree $ filter (\f -> folderTreeName f `notElem` blockedDirs) folders
      keptFiles = filter (\tf -> let fn = takeFileName (typedFilePath tf) in fn `notElem` blockedFiles) files
  in FolderTree name keptFolders keptFiles

-- Minimal runtime hooks so `garrage` can serve as a go-is target itself.
verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> \"--list\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--garrage", routeArgs = [], routePrecog = "\\s -> s == \"garrage ok\"" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout { routeOptoutOption = "--generate-buttons", routeOptoutReason = "generates build-stage buttons before the buttonized phase runs" }
  , RouteOptout { routeOptoutOption = "create", routeOptoutReason = "create a minimal hello-style project via folders" }
  ]

go :: String -> [String] -> IO String
go "--list" [] = pure (show ["--list", "--garrage", "create", "build"])
go "--list" _ = pure "--list expects no arguments"
go "--garrage" [] = pure "garrage ok"
go "--garrage" _ = pure "garrage expects no arguments"
go "--generate-buttons" [root] = generateGarrageButtons root
go "--generate-buttons" [root, mode] = generateGarrageButtonsWithMode root mode
go "--generate-buttons" [root, "--tools-bin", toolsBin] = generateGarrageButtonsWithToolsBin root toolsBin
go "--generate-buttons" [root, mode, "--tools-bin", toolsBin] = generateGarrageButtonsWithModeAndToolsBin root mode toolsBin
go "--generate-buttons" _ = pure "garrage --generate-buttons <root> [--dont-exclude-bootstrap|--bootstrap-only] [--tools-bin <path>]"
go "create" [root, projectName] = createProject root projectName
go "create" _ = pure "usage: garrage create <root> <projectName>"
go "--build" [root, packageRelative] = buildPackage root packageRelative
go "--build" _ = pure "usage: garrage --build <root> <packageRelative>"
go "build" [root, packageRelative] = buildPackage root packageRelative
go "build" _ = pure "usage: garrage build <root> <packageRelative>"
go "unregister" [root, projectName] = unregisterProject root projectName
go "unregister" _ = pure "usage: garrage unregister <root> <projectName>   (legacy)"
go "--unregister" [root, projectName] = unregisterProject root projectName
go "--unregister" _ = pure "usage: garrage.exe --unregister <root> <projectName>   (legacy)"

go "unregister-package" [root, pkgRel] = FP.unregisterPackage root pkgRel
go "unregister-package" _ = pure "usage: garrage unregister-package <root> <package-relative>"
go "--unregister-package" [root, pkgRel] = FP.unregisterPackage root pkgRel
go "--unregister-package" _ = pure "usage: garrage.exe --unregister-package <root> <package-relative>"

go "remove-top-level" [root, top] = FP.removeTopLevelProject root top
go "remove-top-level" _ = pure "usage: garrage remove-top-level <root> <top-level-name>"
go "--remove-top-level" [root, top] = FP.removeTopLevelProject root top
go "--remove-top-level" _ = pure "usage: garrage.exe --remove-top-level <root> <top-level-name>"
go option _ = pure ("unknown garrage option: " ++ option)

-- | Stage API: materialise a `package.nut` from `package.garrage`.
-- This is the canonical Garrage-owned advance operation: it reads
-- `package.garrage` (if present) and writes an idempotent
-- `package.nut` using the `Garrage.garrageToNut` transformation.
advanceToNut :: FilePath -> FilePath -> IO String
advanceToNut root packageRelative = do
  let packageDir = root </> "projects" </> normalise packageRelative
      garragePath = packageDir </> "package.garrage"
      nutPath = packageDir </> "package.nut"
  garrageExists <- doesFileExist garragePath
  if not garrageExists
    then return ("garrage advance skipped " ++ packageRelative ++ ": no package.garrage")
    else do
      garrageText <- RW.readFileStrict garragePath
      RW.writeFileTextAs nutPath (garrageToNut garrageText)
      return ("garrage advance wrote package.nut for " ++ packageRelative)


-- | Generate the garrage build-stage buttons for the workspace.
generateGarrageButtons :: FilePath -> IO String
generateGarrageButtons workspaceRoot =
  generateGarrageButtonsFor workspaceRoot regularOnly Nothing

generateGarrageButtonsWithMode :: FilePath -> String -> IO String
generateGarrageButtonsWithMode workspaceRoot mode =
  case parsePackageSelection mode of
    Just selection -> generateGarrageButtonsFor workspaceRoot selection Nothing
    Nothing -> return ("unknown package selection: " ++ mode)

generateGarrageButtonsWithToolsBin :: FilePath -> FilePath -> IO String
generateGarrageButtonsWithToolsBin workspaceRoot toolsBin =
  generateGarrageButtonsFor workspaceRoot regularOnly (Just toolsBin)

generateGarrageButtonsWithModeAndToolsBin :: FilePath -> String -> FilePath -> IO String
generateGarrageButtonsWithModeAndToolsBin workspaceRoot mode toolsBin =
  case parsePackageSelection mode of
    Just selection -> generateGarrageButtonsFor workspaceRoot selection (Just toolsBin)
    Nothing -> return ("unknown package selection: " ++ mode)

generateGarrageButtonsFor :: FilePath -> PackageSelection -> Maybe FilePath -> IO String
generateGarrageButtonsFor workspaceRoot selection toolsBin = do
  absoluteRoot <- makeAbsolute workspaceRoot
  toolRoot <- traverse makeAbsolute toolsBin
  let projectsRoot = absoluteRoot </> "projects"
      buildDirRoot = absoluteRoot </> ".build"
      shieldingButton = "00-wires-shielding.button"
      wiresEndpoint = toolEndpoint buildDirRoot absoluteRoot toolRoot "wires"
  GButtons.writeButton buildDirRoot shieldingButton wiresEndpoint ["--shielding-scan", ButtonRecord.collectionRootAnchor]
  exists <- doesDirectoryExist projectsRoot
  if not exists
    then do
      GButtons.writeButtons (buildDirRoot </> "build.buttons") [shieldingButton]
      return (stageLine "garrage" [("gen-buttons", "build"), ("n", "0")])
    else do
      packagePaths <- readProjectPackagesWithSelection selection absoluteRoot
      buildSequences <- forM packagePaths $ \packageRelative -> do
        let pkgDir = projectsRoot </> packageRelative
            buttonsDir = pkgDir </> ".buttons"
            sequencePath = buttonsDir </> "build.buttons"
            endpoint = toolEndpoint buttonsDir absoluteRoot toolRoot "garrage"
            rootArg = toolRootArg absoluteRoot toolRoot
        current <- Verification.isStageCurrent absoluteRoot packageRelative "build.stamp"
        buttonExists <- doesFileExist (buttonsDir </> "build-00-cabal-build.button")
        sequenceExists <- doesFileExist sequencePath
        unless (current && buttonExists && sequenceExists) $ do
          unless current (removeStageSkips buttonsDir "build")
          GButtons.writeButton buttonsDir "build-00-cabal-build.button" endpoint ["--build", rootArg, packageRelative]
          GButtons.writeButtons sequencePath ["build-00-cabal-build.button"]
        return (normalise (RW.relativePathFrom buildDirRoot sequencePath))
      GButtons.writeButtons (buildDirRoot </> "build.buttons") (shieldingButton : buildSequences)
      return (stageLine "garrage" [("gen-buttons", "build"), ("n", show (length packagePaths))])

toolExe :: String -> FilePath
toolExe name =
  if os == "mingw32" then name <.> "exe" else name

toolEndpoint :: FilePath -> FilePath -> Maybe FilePath -> String -> FilePath
toolEndpoint buttonsDir root toolsBin name =
  case toolsBin of
    Nothing -> normalise (RW.relativePathFrom buttonsDir (root </> "bin" </> toolExe name))
    Just binDir -> normalise (RW.relativePathFrom buttonsDir (binDir </> toolExe name))

toolRootArg :: FilePath -> Maybe FilePath -> FilePath
toolRootArg _ _ = "{{wires-root}}"

-- | Actual implementation for the "build" command.
-- Runs cabal build for the given package from the workspace project root.
buildPackage :: FilePath -> FilePath -> IO String
buildPackage root packageRelative = do
  let packageDir = root </> "projects" </> normalise packageRelative
  upToDate <- Verification.isStageCurrent root packageRelative "build.stamp"
  if upToDate
    then
      return
        ( stageLine
            "garrage"
            [ ("skip", "build"),
              ("pkg", packageRelative),
              ("reason", "stamp-current")
            ]
        )
    else
      do
        absoluteRoot <- makeAbsolute root
        projectRoot <- Verification.cabalProjectRootForPackage root packageRelative
        cabalFile <- findPackageCabalFile packageDir
        case cabalFile of
          Nothing -> error ("build failed for package: " ++ packageRelative ++ " (no .cabal file)")
          Just cabalPath -> do
            cabalText <- RW.readFileStrict cabalPath
            let packageName = cabalPackageNameFromText cabalText (takeBaseName cabalPath)
                packageTarget = cabalBuildTarget cabalText packageName
            exitCode <-
              runPackageBuild
                absoluteRoot
                projectRoot
                [ "build",
                  packageTarget,
                  "--project-file=cabal.project"
                ]
            case exitCode of
              ExitSuccess ->
                Verification.recordStage root packageRelative "build.stamp"
              _ ->
                let cabalLog = normalise (projectRoot </> ".wires-cabal" </> "cabal-raw.log")
                 in error
                      ( "build failed for package: "
                          ++ packageRelative
                          ++ " (target: "
                          ++ packageTarget
                          ++ "); see "
                          ++ cabalLog
                      )

runPackageBuild :: FilePath -> FilePath -> [String] -> IO ExitCode
runPackageBuild wiresRoot projectRoot cabalArgs = do
  let localWires = wiresRoot </> "bin" </> toolExe "wires"
  localExists <- doesFileExist localWires
  wiresExe <-
    if localExists
      then return (Just localWires)
      else findExecutable (toolExe "wires")
  case wiresExe of
    Just wires ->
      runCapturedBuild
        wires
        ( ["cabal-exec", "build-only", projectRoot, "--"]
            ++ cabalArgs
        )
        Nothing
    Nothing ->
      runQuietCabal projectRoot ("v2-" : cabalArgs)

runCapturedBuild :: FilePath -> [String] -> Maybe FilePath -> IO ExitCode
runCapturedBuild program args mcwd = do
  let spec = Cmd.inheritOutput (Cmd.withCwd mcwd (Cmd.proc program args))
  (_, _, _, processHandle) <- Cmd.createProcess spec
  Cmd.waitForProcess processHandle

runQuietCabal :: FilePath -> [String] -> IO ExitCode
runQuietCabal projectRoot cabalArgs = do
  preparedArgs <- ShortBuildPath.prepareCabalArgs projectRoot cabalArgs
  let spec = Cmd.pipeOutput (Cmd.inDirectory projectRoot (Cmd.proc "cabal" preparedArgs))
  (mbOut, mbErr, _, processHandle) <- Cmd.createProcess spec
  case (mbOut, mbErr) of
    (Just out, Just err) -> do
      _ <- RW.hGetContentsStrict out
      _ <- RW.hGetContentsStrict err
      Cmd.waitForProcess processHandle
    _ -> Cmd.waitForProcess processHandle

readProjectPackages :: FilePath -> IO [FilePath]
readProjectPackages =
  readProjectPackagesWithSelection (includeBootstrap False)

readProjectPackagesWithSelection :: PackageSelection -> FilePath -> IO [FilePath]
readProjectPackagesWithSelection selection root = do
  let projectFile = root </> "projects" </> "wire.project"
  exists <- doesFileExist projectFile
  if not exists
    then readCabalProjectPackagesWithSelection selection root
    else do
      text <- RW.readFileStrict projectFile
      let regularPackages = Descriptor.parseIndentedList "packages:" text
          bootstrapPackages = Descriptor.parseIndentedList "bootstrap-packages:" text
      return (selectPackages selection regularPackages bootstrapPackages)

readCabalProjectPackagesWithSelection :: PackageSelection -> FilePath -> IO [FilePath]
readCabalProjectPackagesWithSelection selection root = do
  let cabalProject = root </> "projects" </> "cabal.project"
  exists <- doesFileExist cabalProject
  if not exists
    then return []
    else do
      text <- RW.readFileStrict cabalProject
      let regularPackages = Descriptor.parseIndentedList "packages:" text
          bootstrapPackages = Descriptor.parseIndentedList "bootstrap-packages:" text
      return (selectPackages selection regularPackages bootstrapPackages)

data PackageSelection =
  PackageSelection
    { includeRegularPackages :: Bool
    , includeBootstrapPackages :: Bool
    }

regularOnly :: PackageSelection
regularOnly = PackageSelection True False

includeBootstrap :: Bool -> PackageSelection
includeBootstrap includeRegular =
  PackageSelection includeRegular True

parsePackageSelection :: String -> Maybe PackageSelection
parsePackageSelection "--dont-exclude-bootstrap" = Just (includeBootstrap True)
parsePackageSelection "--bootstrap-only" = Just (includeBootstrap False)
parsePackageSelection _ = Nothing

selectPackages :: PackageSelection -> [FilePath] -> [FilePath] -> [FilePath]
selectPackages selection regularPackages bootstrapPackages =
  List.nub $
    (if includeRegularPackages selection then regularPackages else []) ++
    (if includeBootstrapPackages selection then bootstrapPackages else [])

removeStageSkips :: FilePath -> String -> IO ()
removeStageSkips buttonsDir prefix = do
  exists <- doesDirectoryExist buttonsDir
  if not exists
    then return ()
    else do
      entries <- listDirectory buttonsDir
      forM_ entries $ \entry ->
        if (prefix `List.isPrefixOf` entry || entry == prefix ++ ".buttons.skip") && ".skip" `List.isSuffixOf` entry
          then removeFile (buttonsDir </> entry)
          else return ()



findPackageCabalFile :: FilePath -> IO (Maybe FilePath)
findPackageCabalFile packageDir = do
  exists <- doesDirectoryExist packageDir
  if not exists
    then return Nothing
    else do
      entries <- listDirectory packageDir
      let cabalFiles = [packageDir </> entry | entry <- entries, takeExtension entry == ".cabal"]
      return (case cabalFiles of
                [] -> Nothing
                (path:_) -> Just path)

cabalPackageNameFromText :: String -> String -> String
cabalPackageNameFromText cabalText fallback =
  case [trim (drop (length "name:") line) | line <- lines cabalText, "name:" `List.isPrefixOf` trimStart line] of
    (name:_) | not (null name) -> name
    _ -> fallback

cabalBuildTarget :: String -> String -> String
cabalBuildTarget cabalText packageName =
  let exeHeader = "executable " ++ packageName
   in if exeHeader `List.isInfixOf` cabalText
        then "exe:" ++ packageName
        else packageName

trim :: String -> String
trim = trimEnd . trimStart

trimStart :: String -> String
trimStart = dropWhile isSpace

trimEnd :: String -> String
trimEnd = reverse . trimStart . reverse
