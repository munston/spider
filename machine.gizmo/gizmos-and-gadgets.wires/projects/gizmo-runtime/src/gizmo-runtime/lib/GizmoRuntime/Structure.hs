module GizmoRuntime.Structure where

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
import GizmoRuntime.InstallFreshness
import GizmoRuntime.Programs
import System.Directory
import System.Environment
import System.Exit
import System.IO
import System.FilePath
import qualified ReadWriteAndType as RW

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
      raw <- RW.readFileStrict actual
      RW.writeFileTextAs actual (renameGizmoAuthority oldName newName raw)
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
          RW.trimTrailing checkResult,
          RW.trimTrailing collectionResult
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
      raw <- RW.readFileStrict authority
      RW.writeFileTextAs authority (renameGadgetAuthority sourceGizmo oldName newName raw)
    _ <- writeEffectiveCabalFor file newName
    checkResult <- load file >>= checkGizmo
    collectionResult <- checkCollectionIntegrity file
    pure $
      unlines
        [ "renamed gadget " ++ sourceGizmo ++ ":" ++ oldName ++ " -> " ++ sourceGizmo ++ ":" ++ newName,
          "  root: " ++ oldRoot ++ " -> " ++ newRoot,
          RW.trimTrailing checkResult,
          RW.trimTrailing collectionResult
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
      raw <- RW.readFileStrict descriptor
      RW.writeFileTextAs descriptor (renamePackageDescriptor oldName newName raw)
    _ <- writeEffectiveCabalFor file gadgetName
    checkResult <- load file >>= checkGizmo
    collectionResult <- checkCollectionIntegrity file
    pure $
      unlines
        [ "renamed package " ++ oldName ++ " -> " ++ newName,
          "  gadget: " ++ unGizmoName (gizmoName source) ++ ":" ++ gadgetName,
          "  root: " ++ oldRoot ++ " -> " ++ newRoot,
          RW.trimTrailing checkResult,
          RW.trimTrailing collectionResult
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
          RW.trimTrailing checkResult,
          RW.trimTrailing collectionResult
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
    raw <- RW.readFileStrict oldDescriptor
    RW.writeFileTextAs oldDescriptor (renameStageName oldName newName raw)
    renamePath oldDescriptor newDescriptor
  descriptors <- filter ((== ".wire") . takeExtension) <$> listDirectory root
  when (not oldExists && length descriptors == 1) $ do
    let descriptor = root </> head descriptors
    raw <- RW.readFileStrict descriptor
    RW.writeFileTextAs descriptor (renameStageName oldName newName raw)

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
    raw <- RW.readFileStrict oldCabal
    RW.writeFileTextAs oldCabal (renamePackageDescriptor oldName newName raw)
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
    RW.writeFileTextAs authority renderedAuthority
    checkResult <- load authority >>= checkGizmo
    collectionResult <- checkCollectionIntegrity authority
    pure $
      unlines
        [ "deleted gadget " ++ unGizmoName (gizmoName source) ++ ":" ++ gadget,
          "  removed: " ++ gadgetDir,
          "  authority: " ++ authority,
          RW.trimTrailing checkResult,
          RW.trimTrailing collectionResult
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
          raw <- RW.readFileStrict authority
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
    RW.writeFileTextAs newAuth (unlines newLines)
    RW.writeFileTextAs file (unlines remainingLines)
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
            RW.trimTrailing chkNew,
            RW.trimTrailing chkSrc,
            RW.trimTrailing collectionCheck
          ]
            ++ map ("note: " ++) (splitNotes assessment)
        )

-- List gadgets whose merge provenance marks them as restorable gizmo divisions.
