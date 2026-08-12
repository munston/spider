module GizmoRuntime.Lifecycle where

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
  RW.writeFileTextAs out rendered
  pure ("wrote " ++ out ++ "\n")

-- Split a single gadget out of the operating gizmo into its own new gizmo -- the
-- inverse of folding it in. Merge provenance (division comments) is used to
-- validate that this split restores a known pre-merge configuration. The gadget's
-- intra-gizmo junctions become cross-gizmo (qualified with the source gizmo name,
-- plus a use-gizmo import), its lines are removed from the source authority, and
-- its buttons/onepush regenerate at the new home. Reverse junctions (another gadget
-- junctioning TO this one) are not handled; the split gadget is expected to be a
-- consumer, not a provider.
