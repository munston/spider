module Gofur.Install where

import Control.Exception (IOException, try)
import Control.Monad
import qualified Data.List as List
import Data.Char
import Folders.StageLine
import System.Directory
import System.Exit
import System.FilePath
import System.IO
import System.Info
import ReadWriteAndType.CommandProcessor
import qualified Garrage
import qualified Garrage.Buttons as Buttons
import qualified Garrage.Descriptor as Descriptor
import qualified Garrage.Verification as GarrageVerification
import qualified Gofur.Codegen as Codegen
import qualified Gofur.Verification as Verification
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd
import qualified Garrage.ShortBuildPath as ShortBuildPath

garrageToNutFile :: FilePath -> FilePath -> IO String
garrageToNutFile root packageRelative = do
  let packageDir = root </> "projects" </> packageRelative
      garragePath = packageDir </> "package.garrage"
      nutPath = packageDir </> "package.nut"
  garrageExists <- doesFileExist garragePath
  if not garrageExists
    then return ("gofur skipped " ++ packageRelative ++ ": no package.garrage")
    else do
      garrageText <- RW.readFileStrict garragePath
      RW.writeFileTextAs nutPath (Garrage.garrageToNut garrageText)
      return ("gofur wrote package.nut for " ++ packageRelative)

genExe :: FilePath -> FilePath -> FilePath -> IO String
genExe root packageRelative outSubdir = do
  let packageDir = root </> "projects" </> packageRelative
      packageName = takeFileName packageRelative
      outDir = packageDir </> outSubdir
      exeDir = outDir </> "exe"
      cabalName = Descriptor.cabalPackageName packageName
  upToDate <- Verification.isWiresInstallCurrent root packageRelative
  if upToDate
    then return ("gofur skipped " ++ packageRelative ++ ": install stamp current")
    else do
      createDirectoryIfMissing True exeDir
      nutText <- readOrCreateNut root packageRelative
      case Descriptor.parseField "go-is:" nutText of
        Nothing -> return ("gofur skipped " ++ packageRelative ++ ": no go-is")
        Just goTarget -> do
          let target = Descriptor.splitGoTarget goTarget
              moduleName = Descriptor.goTargetModule target
              fn = Descriptor.goTargetFunction target
              expectedModulePath = Descriptor.moduleFilePath moduleName
              moduleFileCandidate = packageDir </> "lib" </> expectedModulePath

          -- if the module isn't at the classic package root/lib path, search
          -- recursively under the package directory (covers garrage src/<pkg>/lib layout)
          moduleFile <- do
            existsAtCandidate <- doesFileExist moduleFileCandidate
            if existsAtCandidate
              then return moduleFileCandidate
              else do
                found <- findFileRecursive packageDir (takeFileName expectedModulePath)
                case found of
                  Just p -> return p
                  Nothing -> return ""

          if null moduleFile
            then return ("gofur failed: missing module " ++ moduleName)
            else do
              srcText <- RW.readFileStrict moduleFile
              if not (Descriptor.checkFunctionExists srcText fn)
                then return ("gofur failed: go function missing: " ++ fn)
                else do
                  let depends = Descriptor.parseIndentedList "depends:" nutText
                      boltPath = packageDir </> "package.bolt"
                  boltExists <- doesFileExist boltPath
                  boltDepends <- if boltExists
                    then fmap (Descriptor.parseIndentedList "depends:") (RW.readFileStrict boltPath)
                    else return []
                  let mergedDepends = List.nub (depends ++ boltDepends)
                      exposes = case Descriptor.parseIndentedList "exposes:" nutText of
                        [] -> [moduleName]
                        values -> values
                  RW.writeFileTextAs (exeDir </> "Main.hs") (Codegen.renderGoMain moduleName False)
                  -- Safety guard: do not write a .cabal into a package root that already
                  -- contains any .cabal file, or when outSubdir indicates the package root (".").
                  let packageRoot = packageDir
                  cabalFilesRoot <- listDirectory packageRoot
                  let cabalCandidatesRoot = filter (".cabal" `List.isSuffixOf`) cabalFilesRoot
                  if outSubdir == "." && not (null cabalCandidatesRoot)
                    then return ("gofur skipped cabal write for " ++ packageRelative ++ ": existing .cabal present")
                    else do
                      RW.writeFileTextAs (outDir </> cabalName <.> "cabal") (renderTwoStanzaCabal packageName exposes mergedDepends)
                      return ("gofur generated exe and cabal for " ++ packageRelative ++ " -> " ++ outDir)

-- Recursively search for a file with the given name under base directory.
findFileRecursive :: FilePath -> FilePath -> IO (Maybe FilePath)
findFileRecursive base name = do
  entries <- listDirectory base
  let loop [] = return Nothing
      loop (e:es) = do
        let p = base </> e
        isDir <- doesDirectoryExist p
        isFile <- doesFileExist p
        if isFile && takeFileName p == name
          then return (Just p)
          else if isDir
            then do
              r <- findFileRecursive p name
              case r of
                Just _ -> return r
                Nothing -> loop es
            else loop es
  loop entries

installRoot :: FilePath -> IO String
installRoot root = do
  packagePaths <- readProjectPackages root
  results <- forM packagePaths $ \packageRelative -> do
    -- Do NOT auto-generate an exe/cabal during normal install runs.
    -- `genExe` is available as an explicit command only, to avoid creating
    -- or overwriting package .cabal files in the package root.
    installPackage root packageRelative
  return
    ( stageLine "gofur" [("install", "ok"), ("n", show (length results))]
        ++ (if null results then "" else "\n" ++ unlines results)
    )

installPackage :: FilePath -> FilePath -> IO String
installPackage root packageRelative = do
  absoluteRoot <- makeAbsolute root
  packageName <- resolveInstallPackageName absoluteRoot packageRelative
  projectRoot <- GarrageVerification.cabalProjectRootForPackage absoluteRoot packageRelative
  let installDir = absoluteRoot </> "bin"
  upToDate <- Verification.isWiresInstallCurrent absoluteRoot packageRelative
  -- A current stamp only proves an install happened; the skip is valid only if
  -- the installed artefact still exists (clean removes bin but leaves stamps).
  installedExists <- doesFileExist (installDir </> toolExe packageName)
  if upToDate && installedExists
    then
      return
        ( stageLine
            "gofur"
            [ ("skip", "install"),
              ("pkg", packageRelative),
              ("reason", "stamp-current")
            ]
        )
    else do
      createDirectoryIfMissing True installDir
      let target = installDir </> toolExe packageName
      code' <- installWithRetry absoluteRoot projectRoot packageName installDir target
      case code' of
        ExitSuccess -> do
          Verification.recordWiresInstallStamp absoluteRoot packageRelative
        _ ->
          fail
            ( "gofur install failed for: "
                ++ packageRelative
                ++ "; see "
                ++ normalise (projectRoot </> ".wires-cabal" </> "cabal-raw.log")
            )

-- | Install, and if the target is locked, move it aside and install again.
--
-- Windows refuses to overwrite a running executable but will rename it, which
-- is why the aside exists at all. What it must not do is leave the tree worse
-- than it found it, and it did both ways: a successful retry abandoned the old
-- binary for ever, so the directory silently accumulated .old, .old1, .old2;
-- and a failed retry left no executable at that path at all, having moved the
-- only working copy away and then not replaced it. That is how the connector
-- came to be missing from bin entirely, with three stale copies beside it.
--
-- So the aside is now bookkeeping with an end in both directions: discarded
-- when the replacement lands, and put back when it does not. One fixed name,
-- because there is never more than one in flight.
--
-- A target already in use is stepped aside before the first attempt rather
-- than after a failed one. The bootstrap tools install over themselves --
-- every install button for gizmo-runtime is run by bin\\gizmo-runtime.exe and
-- installs to that same path -- so for them the first attempt is not merely
-- likely to fail, it cannot succeed. Discovering that by running a full cabal
-- install, writing six sdist tarballs and resolving dependencies, only to fail
-- at the final copy and do all of it again, is a guaranteed wasted pass and it
-- printed an access-denied error that read like a fault.
--
-- The probe is what keeps this safe. Renaming unconditionally would leave the
-- canonical path empty for the length of every install, and an interrupted run
-- would leave the tool missing from bin -- the failure the paragraph above
-- describes. Renaming only what is genuinely mapped confines that window to
-- the case that already required it.
installWithRetry :: FilePath -> FilePath -> String -> FilePath -> FilePath -> IO ExitCode
installWithRetry wiresRoot projectRoot packageName installDir target = do
  inUse <- targetInUse target
  if inUse
    then do
      aside <- renameTargetAside target
      code <- runQuietInstall wiresRoot projectRoot packageName installDir
      settleAside target aside code
    else do
      code <- runQuietInstall wiresRoot projectRoot packageName installDir
      case code of
        ExitSuccess -> pure ExitSuccess
        _ -> do
          aside <- renameTargetAside target
          retry <- runQuietInstall wiresRoot projectRoot packageName installDir
          settleAside target aside retry

-- | Discard the aside when the replacement landed, put it back when it did not.
settleAside :: FilePath -> Maybe FilePath -> ExitCode -> IO ExitCode
settleAside target aside code =
  case aside of
    Nothing -> pure code
    Just moved ->
          if code == ExitSuccess
            then do
              -- Best effort, because the aside is very often this process's
              -- own running image: gizmo-runtime drives the install that
              -- replaces gizmo-runtime. Windows lets us rename a mapped
              -- executable but never delete one, so this remove is expected
              -- to fail in exactly the case the aside exists for. Failing
              -- here reported a completed install as a failed one -- the new
              -- binary was already in place -- and stopped the installer on
              -- the last step of a successful bootstrap.
              --
              -- Leaving it is what the fixed name is for: the next run clears
              -- it before renaming, by which time it is no longer running.
              present <- doesFileExist moved
              when present (void (tryRemoveFile moved))
              pure ExitSuccess
            else do
              replaced <- doesFileExist target
              unless replaced (renameFile moved target)
              pure code

-- | Whether the target cannot be replaced where it stands.
--
-- Windows will rename a mapped executable but will not open one for writing,
-- overwrite it or delete it. Opening for write is therefore the question
-- "would an install of this fail?", asked without touching the file.
targetInUse :: FilePath -> IO Bool
targetInUse path = do
  exists <- doesFileExist path
  if not exists
    then pure False
    else do
      outcome <- try (withFile path ReadWriteMode (const (pure ()))) :: IO (Either IOException ())
      pure (either (const True) (const False) outcome)

runQuietInstall :: FilePath -> FilePath -> String -> FilePath -> IO ExitCode
runQuietInstall _ projectRoot packageName installDir = do
  args <-
    ShortBuildPath.prepareCabalArgs
      projectRoot
      [ "install",
        "exe:" ++ packageName,
        "--project-file=cabal.project",
        "--install-method=copy",
        "--installdir=" ++ installDir,
        "--overwrite-policy=always"
      ]
  runCapturedProcess "cabal" args (Just projectRoot)

runCapturedProcess :: FilePath -> [String] -> Maybe FilePath -> IO ExitCode
runCapturedProcess program args mcwd = do
  let prettyCabal = "cabal-exec" `elem` args
      base = Cmd.withCwd mcwd (Cmd.proc program args)
      spec = if prettyCabal then Cmd.inheritOutput base else Cmd.pipeOutput base
  if prettyCabal
    then do
      (_, _, _, processHandle) <- Cmd.createProcess spec
      Cmd.waitForProcess processHandle
    else do
      -- Report what failed. The output was captured and then dropped, so an
      -- install that failed said only "gofur install failed for: <package>"
      -- and pointed at the build log, which described a build that had
      -- succeeded. The reason never reached anyone.
      (code, out, err) <- Cmd.readCreateProcessWithExitCode (Cmd.withCwd mcwd (Cmd.proc program args)) ""
      when (code /= ExitSuccess) $ do
        RW.putStrLn ("gofur install failed: " ++ program ++ " " ++ unwords args)
        mapM_ (RW.putStrLn . ("  " ++)) (take 40 (filter (not . null) (lines (out ++ "\n" ++ err))))
      pure code

-- | Move a locked target out of the way, reporting where it went.
--
-- A single fixed name rather than a fresh numbered one each time. Numbering
-- guaranteed the directory filled with abandoned binaries, since nothing ever
-- looked at them again; one name means a leftover from an interrupted run is
-- simply the next run's to clear.
-- A leftover under the fixed name is normally the previous run's abandoned
-- binary and deletes cleanly. It is not always: when a tool installs over
-- itself twice in one session the leftover can still be a running image, and
-- deleting it is refused. That must not stop the rename, because the rename is
-- the step that unblocks the install. Fall back to a numbered name for that
-- case only, so the ordinary path still uses one fixed name and the directory
-- does not accumulate copies.
renameTargetAside :: FilePath -> IO (Maybe FilePath)
renameTargetAside path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      aside <- chooseAside path
      renameFile path aside
      pure (Just aside)

chooseAside :: FilePath -> IO FilePath
chooseAside path = do
  let fixed = path ++ ".replacing"
  stale <- doesFileExist fixed
  if not stale
    then pure fixed
    else do
      cleared <- tryRemoveFile fixed
      if cleared then pure fixed else numberedAside path 1

-- | The first free @.replacing.N@, for when the fixed name is held by a
-- running image.
numberedAside :: FilePath -> Int -> IO FilePath
numberedAside path n = do
  let candidate = path ++ ".replacing." ++ show n
  taken <- doesFileExist candidate
  if not taken
    then pure candidate
    else do
      cleared <- tryRemoveFile candidate
      if cleared then pure candidate else numberedAside path (n + 1)

-- | Remove a file, reporting whether it went. A running executable cannot be
-- deleted on Windows, and that is a fact to route around rather than an error.
tryRemoveFile :: FilePath -> IO Bool
tryRemoveFile path = do
  outcome <- try (removeFile path) :: IO (Either IOException ())
  pure (either (const False) (const True) outcome)

resolveInstallPackageName :: FilePath -> FilePath -> IO String
resolveInstallPackageName = Verification.resolveInstalledExeBase

generateGofurButtons :: FilePath -> IO String
generateGofurButtons root =
  generateGofurButtonsFor regularOnly root Nothing

generateGofurButtonsWithMode :: FilePath -> String -> IO String
generateGofurButtonsWithMode root mode =
  case parsePackageSelection mode of
    Just selection -> generateGofurButtonsFor selection root Nothing
    Nothing -> return ("unknown package selection: " ++ mode)

generateGofurButtonsWithToolsBin :: FilePath -> FilePath -> IO String
generateGofurButtonsWithToolsBin root toolsBin =
  generateGofurButtonsFor regularOnly root (Just toolsBin)

generateGofurButtonsWithModeAndToolsBin :: FilePath -> String -> FilePath -> IO String
generateGofurButtonsWithModeAndToolsBin root mode toolsBin =
  case parsePackageSelection mode of
    Just selection -> generateGofurButtonsFor selection root (Just toolsBin)
    Nothing -> return ("unknown package selection: " ++ mode)

generateGofurButtonsFor :: PackageSelection -> FilePath -> Maybe FilePath -> IO String
generateGofurButtonsFor selection root toolsBin = do
  absoluteRoot <- makeAbsolute root
  toolRoot <- traverse makeAbsolute toolsBin
  packagePaths <- readProjectPackagesWithSelection selection absoluteRoot
  let installDir = absoluteRoot </> ".install"
  cleanupInactivePhaseButtons absoluteRoot packagePaths "install"
  sequences <- forM packagePaths $ \packageRelative -> do
    let packageDir = absoluteRoot </> "projects" </> packageRelative
        buttonsDir = packageDir </> ".buttons"
        sequencePath = buttonsDir </> "install.buttons"
        endpoint = toolEndpoint buttonsDir absoluteRoot toolRoot "gofur"
        rootArg = toolRootArg absoluteRoot toolRoot
    -- Materialise the generated executable source immediately before install.
    -- The cabal executable stanza is durable, so the matching exe/Main.hs
    -- must be regenerated by gofur rather than assumed to exist.
    cabalFiles <- listDirectory packageDir
    let cabalCandidates = filter (".cabal" `List.isSuffixOf`) cabalFiles
    hasExe <- fmap or $ forM cabalCandidates $ \c -> do
      let path = packageDir </> c
      exists <- doesFileExist path
      if not exists
        then return False
        else do
          txt <- RW.readFileStrict path
          return ("executable " `List.isInfixOf` txt)

    let entries = if hasExe then ["install-00-cabal-install.button"] else []
    current <- Verification.isWiresInstallCurrent absoluteRoot packageRelative
    if current then return () else removeStageSkips buttonsDir "install"
    cleanupStalePhaseArtifacts buttonsDir "install" ("install.buttons" : entries)

    if hasExe
      then do
        Buttons.writeButton buttonsDir "install-00-cabal-install.button" endpoint ["install-package", rootArg, packageRelative]
        Buttons.writeButtons sequencePath entries
      else do
        Buttons.writeButtons sequencePath []
    return (normalise (RW.relativePathFrom installDir sequencePath))
  Buttons.writeButtons (installDir </> "install.buttons") sequences
  return (stageLine "gofur" [("gen-buttons", "install"), ("n", show (length packagePaths))])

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

-- Remove any `install-00-generate-exe.button` lines from a sequence file.
-- (sanitization removed; generator no longer emits install-00 entries)

readOrCreateNut :: FilePath -> FilePath -> IO String
readOrCreateNut root packageRelative = do
  let packageDir = root </> "projects" </> packageRelative
      nutPath = packageDir </> "package.nut"
  nutExists <- doesFileExist nutPath
  if nutExists
    then RW.readFileStrict nutPath
    else do
      -- try to locate any .nut file under the package directory (covers garrage src/<pkg>/package.nut)
      found <- findFirstNut packageDir
      case found of
        Just p -> RW.readFileStrict p
        Nothing -> do
          _ <- garrageToNutFile root packageRelative
          RW.readFileStrict nutPath

readProjectPackages :: FilePath -> IO [FilePath]
readProjectPackages =
  readProjectPackagesWithSelection regularOnly

readProjectPackagesWithSelection :: PackageSelection -> FilePath -> IO [FilePath]
readProjectPackagesWithSelection selection root = do
  let projectsWires = root </> "projects" </> "projects.wires"
  pwExists <- doesFileExist projectsWires
  if pwExists
    then do
      -- `projects/projects.wires` supports two forms:
      -- 1) simple list: one package path per non-empty line
      -- 2) sectioned form mirroring `wire.project`:
      --    packages:\n    <space>path\n    bootstrap-packages:\n    <space>path
      text <- RW.readFileStrict projectsWires
      let raw = lines text
          stripComments s = takeWhile (/= '#') s
          trim s = let f = reverse . dropWhile isSpace in f (f s)
          cleaned = map (trim . stripComments) raw
          nonEmpty = filter (not . null) cleaned
          -- parse sections if present
          hasSections = any (`elem` ["packages:", "bootstrap-packages:"]) nonEmpty
      if not hasSections
        then do
          valid <- validatePackageEntries root nonEmpty
          return (selectPackages selection valid [])
        else do
          let go [] _ accReg accBoot = (reverse accReg, reverse accBoot)
              go (l:ls) mode accReg accBoot
                | l == "packages:" = go ls "packages" accReg accBoot
                | l == "bootstrap-packages:" = go ls "boot" accReg accBoot
                | mode == "packages" = go ls mode (l:accReg) accBoot
                | mode == "boot" = go ls mode accReg (l:accBoot)
                | otherwise = go ls mode accReg accBoot
              (regs, boots) = go nonEmpty "" [] []
          validRegs <- validatePackageEntries root regs
          validBoots <- validatePackageEntries root boots
          return (selectPackages selection validRegs validBoots)
    else do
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
      validatePackageEntries root (selectPackages selection regularPackages bootstrapPackages)

data PackageSelection =
  PackageSelection
    { includeRegularPackages :: Bool
    , includeBootstrapPackages :: Bool
    }

regularOnly :: PackageSelection
regularOnly = PackageSelection True False

parsePackageSelection :: String -> Maybe PackageSelection
parsePackageSelection "--dont-exclude-bootstrap" = Just (PackageSelection True True)
parsePackageSelection "--bootstrap-only" = Just (PackageSelection False True)
parsePackageSelection _ = Nothing

selectPackages :: PackageSelection -> [FilePath] -> [FilePath] -> [FilePath]
selectPackages selection regularPackages bootstrapPackages =
  List.nub $
    (if includeRegularPackages selection then regularPackages else []) ++
    (if includeBootstrapPackages selection then bootstrapPackages else [])

renderTwoStanzaCabal :: String -> [String] -> [String] -> String
renderTwoStanzaCabal packageName exposedModules depends =
  let cabalName = Descriptor.cabalPackageName packageName
      packageDepends = filter (`notElem` [cabalName, "base"]) depends
      header =
        [ "cabal-version: 3.0"
        , "name: " ++ cabalName
        , "version: 0.1.0.0"
        , "build-type: Simple"
        , ""
        , "library"
        , "  exposed-modules:"
        ] ++ map ("      " ++) exposedModules ++
        [ "  hs-source-dirs:"
        , "      lib"
        , "  build-depends:"
        , "      base >=4.14 && <5"
        ]
      footer =
        [ "  default-language:"
        , "      Haskell2010"
        , "  ghc-options: -Wall"
        , ""
        , "executable " ++ packageName
        , "  main-is:"
        , "      Main.hs"
        , "  hs-source-dirs:"
        , "      exe"
        , "  build-depends:"
        , "      base >=4.14 && <5"
        , "    , " ++ cabalName
        , "  default-language:"
        , "      Haskell2010"
        , "  ghc-options: -Wall"
        ]
  in unlines (header ++ map ("    , " ++) packageDepends ++ [""] ++ footer)

exeNutContent :: String -> String
exeNutContent packageName =
  unlines
    [ "name: " ++ packageName ++ "-exe"
    , "depends:"
    , "exposes:"
    , ""
    ]

renderBolt :: [String] -> String
renderBolt depends =
  unlines ("depends:" : map ("  " ++) depends)

waitForCreatedProcess :: Maybe Handle -> Maybe Handle -> Maybe Handle -> ProcessHandle -> IO ExitCode
waitForCreatedProcess _ _ _ processHandle =
  Cmd.waitForProcess processHandle


-- Validate that package entries correspond to existing buildable folders.
-- A valid package directory is one that exists under `projects/` and
-- contains either a `cabal.project` file, a `wire.project` file, or a
-- `.buttons` directory. Returns the subset of entries that are valid.
validatePackageEntries :: FilePath -> [FilePath] -> IO [FilePath]
validatePackageEntries root entries = do
  let projectsRoot = root </> "projects"
  fmap concat $ forM entries $ \e -> do
    let pkgDir = projectsRoot </> e
        cabalP = pkgDir </> "cabal.project"
        wireP = pkgDir </> "wire.project"
        buttonsD = pkgDir </> ".buttons"
    existsDir <- doesDirectoryExist pkgDir
    if not existsDir
      then do
        RW.putStrLn ("gofur skipped " ++ e ++ ": missing directory")
        return []
      else do
        hasCabal <- doesFileExist cabalP
        hasWire <- doesFileExist wireP
        hasButtons <- doesDirectoryExist buttonsD
        if hasCabal || hasWire || hasButtons
          then return [e]
          else do
            RW.putStrLn ("gofur skipped " ++ e ++ ": no cabal.project, wire.project, or .buttons found")
            return []

findFirstNut :: FilePath -> IO (Maybe FilePath)
findFirstNut base = do
  exists <- doesDirectoryExist base
  if not exists
    then return Nothing
    else do
      entries <- listDirectory base
      let loop [] = return Nothing
          loop (e:es) = do
            let p = base </> e
            isDir <- doesDirectoryExist p
            isFile <- doesFileExist p
            if isFile && takeExtension p == ".nut"
              then return (Just p)
              else if isDir
                then do
                  r <- findFirstNut p
                  case r of
                    Just _ -> return r
                    Nothing -> loop es
                else loop es
      loop entries


-- | Stage API: materialise a `package.bolt` and `exe/Main.hs` from
-- an existing `package.nut`. This is the canonical Gofur-owned
-- advance operation: it writes `package.bolt` describing executable
-- dependency on the package and emits a generated `exe/Main.hs`.
advanceToBolt :: FilePath -> FilePath -> IO String
advanceToBolt root packageRelative = do
  let packageDir = root </> "projects" </> packageRelative
      nutPath = packageDir </> "package.nut"
      boltPath = packageDir </> "package.bolt"
      exeDir = packageDir </> "exe"
      packageName = takeFileName packageRelative
  nutExists <- doesFileExist nutPath
  if not nutExists
    then return ("gofur advance skipped " ++ packageRelative ++ ": no package.nut")
    else do
      nutText <- RW.readFileStrict nutPath
      case Descriptor.parseField "go-is:" nutText of
        Nothing -> return ("gofur advance skipped " ++ packageRelative ++ ": no go-is in nut")
        Just goTarget -> do
          let target = Descriptor.splitGoTarget goTarget
              moduleName = Descriptor.goTargetModule target
          createDirectoryIfMissing True exeDir
          RW.writeFileTextAs (exeDir </> "Main.hs") (Codegen.renderGoMain moduleName False)
          RW.writeFileTextAs boltPath (renderBolt [packageName])
          return ("gofur advance wrote package.bolt and exe/Main.hs for " ++ packageRelative)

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

cleanupInactivePhaseButtons :: FilePath -> [FilePath] -> String -> IO ()
cleanupInactivePhaseButtons root activePackages phase = do
  buttonsDirs <- discoverButtonsDirs (root </> "projects")
  let active = map normalise activePackages
  forM_ buttonsDirs $ \buttonsDir -> do
    let packageRelative = normalise (makeRelative (root </> "projects") (takeDirectory buttonsDir))
    if packageRelative `elem` active
      then return ()
      else removePhaseFiles buttonsDir phase

discoverButtonsDirs :: FilePath -> IO [FilePath]
discoverButtonsDirs projectsRoot = do
  exists <- doesDirectoryExist projectsRoot
  if not exists
    then return []
    else do
      projects <- listDirectory projectsRoot
      fmap concat $ forM projects $ \projectName -> do
        let srcRoot = projectsRoot </> projectName </> "src"
        srcExists <- doesDirectoryExist srcRoot
        if not srcExists
          then return []
          else do
            packages <- listDirectory srcRoot
            return [srcRoot </> packageName </> ".buttons" | packageName <- packages]

removePhaseFiles :: FilePath -> String -> IO ()
removePhaseFiles buttonsDir phase = do
  exists <- doesDirectoryExist buttonsDir
  if not exists
    then return ()
    else do
      entries <- listDirectory buttonsDir
      forM_ entries $ \entry ->
        if phase `List.isPrefixOf` entry
          then removeFile (buttonsDir </> entry)
          else return ()

cleanupStalePhaseArtifacts :: FilePath -> String -> [FilePath] -> IO ()
cleanupStalePhaseArtifacts buttonsDir phase keep = do
  exists <- doesDirectoryExist buttonsDir
  when exists $ do
    entries <- listDirectory buttonsDir
    forM_ entries $ \entry ->
      when (phase `List.isPrefixOf` entry && entry `notElem` keep && takeExtension entry `elem` [".button", ".buttons"]) $ do
        fileExists <- doesFileExist (buttonsDir </> entry)
        when fileExists (removeFile (buttonsDir </> entry))
