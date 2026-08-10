{-# LANGUAGE ScopedTypeVariables #-}

-- | Source-only shipment of the whole collection as a tar.gz.
--
-- Shipping stages a copy of the tree, cleans every gadget in the copy through
-- the copy's own Elliot, strips repository state that is not source, and
-- archives what is left. The live tree is never touched: everything happens
-- under a staging directory that is removed whether the run succeeds or fails.
--
-- Cleaning calls the gizmo-runtime library directly against the staged copy's
-- own authority files. Confinement comes from that authority path, not from
-- which binary runs: an authority inside the copy names gadget roots inside the
-- copy, so the live tree is never a candidate. Doing it in process also means
-- shipping needs no executables at all beyond tar, which is what lets a linked
-- consumer such as llambda-micron ship without carrying a toolset of exes.
--
-- Nothing here knows any product. Whatever a gadget generates is that gadget's
-- to remove in its own clean, which this calls for every gadget every authority
-- declares. Naming a particular gizmo's generated directories here would put
-- knowledge of a product inside the machine layer, where it does not belong and
-- would rot the moment that product changed.
module Elliot.Ship where

import Control.Exception
import Control.Monad
import Data.List
import qualified GizmoRuntime
import System.Directory
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
import qualified ReadWriteAndType as RW

-- | Repository state that is not source and must not reach the archive.
--
-- These are collection-level working directories rather than anything a gadget
-- owns, so no gadget's clean would remove them.
repositoryStateDirs :: [String]
repositoryStateDirs =
  [".forks", ".gremlin-scratch", "terminals", "agent-tools", "inbox", ".codex-installer-log"]

-- | The binaries and lifecycle metadata a cold tree needs to install itself.
--
-- Cleaning removes these from the copy, so they are put back afterwards. Without
-- them the shipped tree cannot bootstrap, because the installer needs the tools
-- to exist before it can build the tools.
bootstrapFiles :: [FilePath]
bootstrapFiles =
  [ "machine.gizmo" </> "self.wires" </> "bin" </> "wires.exe",
    "machine.gizmo" </> "self.wires" </> "bin" </> "buttons.exe",
    "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "bin" </> "gizmo-runtime.exe",
    "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "bin" </> "operations-hs.exe",
    "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "bin" </> "merlin.exe",
    "machine.gizmo" </> "elliot.wires" </> "bin" </> "elliot.exe"
  ]

bootstrapRequiredDirs :: [FilePath]
bootstrapRequiredDirs =
  [ "machine.gizmo" </> "elliot.wires" </> ".build",
    "machine.gizmo" </> "elliot.wires" </> ".install"
  ]

bootstrapOptionalDirs :: [FilePath]
bootstrapOptionalDirs =
  [ "machine.gizmo" </> "elliot.wires" </> ".test",
    "machine.gizmo" </> "elliot.wires" </> "projects" </> "elliot" </> "src" </> "elliot" </> ".buttons"
  ]

-- | Ship the collection rooted at the given path, writing into an output directory.
--
-- @extraStrip@ names further directories, relative to the copy, to remove after
-- the gadget cleans have run. Elliot itself always passes none: it is the seam
-- through which a product package can strip what it knows about without that
-- knowledge being written into the machine layer. A caller that passes paths is
-- asserting they are its own to remove.
ship :: [FilePath] -> FilePath -> Maybe FilePath -> IO String
ship extraStrip root maybeOut = do
  absoluteRoot <- canonicalizePath root
  let name = takeFileName (dropTrailingPathSeparator absoluteRoot)
  out <- canonicalizePath (maybe (takeDirectory absoluteRoot) id maybeOut)
  when (isPrefixOf (addTrailingPathSeparator absoluteRoot) (addTrailingPathSeparator out)) $
    fail "ship: output directory must be outside the source tree"
  createDirectoryIfMissing True out
  temp <- getTemporaryDirectory
  stage <- freshStageDir temp name
  let copy = stage </> name
      archive = out </> (name ++ ".tar.gz")
      part = archive ++ ".part"
  result <- try (shipStaged extraStrip absoluteRoot name copy stage archive part)
  safeRemoveDir stage
  case result of
    Left err -> do
      safeRemoveFile part
      throwIO (err :: SomeException)
    Right () -> pure (archive ++ "\n")

shipStaged :: [FilePath] -> FilePath -> String -> FilePath -> FilePath -> FilePath -> FilePath -> IO ()
shipStaged extraStrip absoluteRoot name copy stage archive part = do
  RW.putStrLn "ship: copy source tree"
  copyTree [name ++ ".tar.gz", name ++ ".tar.gz.part"] copyExcludedDirs absoluteRoot copy

  cleanStagedGizmos copy

  forM_ repositoryStateDirs (removeStaged copy . (copy </>))
  previous <- topLevelPreviousDirs copy
  forM_ previous (removeStaged copy)
  forM_ extraStrip (removeStaged copy . (copy </>))

  restoreBootstrapTools absoluteRoot copy
  safeRemoveFile (copy </> "machine.gizmo" </> "self.wires" </> "installer_backup.bat")

  safeRemoveFile part

  RW.putStrLn "ship: create archive"
  runTool "tar" ["-C", stage, "-czf", part, name]
  renameFile part archive

-- | Build output, which a source shipment never carries.
--
-- The staged copy sits two directories deeper than the tree it came from, and
-- cabal's build paths are already close to the Windows MAX_PATH limit in place,
-- so copying these would fail outright on the longest of them. Cleaning removes
-- them from the copy in any case, making the copy pure waste even where it fits.
copyExcludedDirs :: [String]
copyExcludedDirs = ["dist-newstyle"]

-- | Copy the tree, skipping junctions, build output, and a previous archive.
copyTree :: [String] -> [String] -> FilePath -> FilePath -> IO ()
copyTree excludedFiles excludedDirs source destination = do
  createDirectoryIfMissing True destination
  entries <- listDirectory source
  forM_ entries $ \entry -> do
    let from = source </> entry
        to = destination </> entry
    link <- pathIsSymbolicLink from `catch` \(_ :: SomeException) -> pure False
    unless (link || entry `elem` excludedFiles) $ do
      isDir <- doesDirectoryExist from
      if isDir
        then unless (entry `elem` excludedDirs) (copyTree excludedFiles excludedDirs from to)
        else copyFile from to

-- | Clean every gadget declared by every authority in the staged copy.
cleanStagedGizmos :: FilePath -> IO ()
cleanStagedGizmos copy = do
  RW.putStrLn "ship: clean staged gizmos"
  entries <- listDirectory copy
  forM_ (sort entries) $ \entry ->
    when (takeExtension entry == ".gizmo") $ do
      let authority = copy </> entry </> (dropExtension entry ++ ".gadgets")
      present <- doesFileExist authority
      when present $ do
        gadgets <- declaredGadgets authority
        forM_ gadgets $ \gadget -> do
          RW.putStrLn ("  clean: " ++ entry ++ " gadget " ++ gadget)
          report <- GizmoRuntime.cleanGadget authority gadget
          RW.putStr (indentReport report)

-- | The gadget names an authority declares, in declaration order.
declaredGadgets :: FilePath -> IO [String]
declaredGadgets authority = do
  text <- RW.readFileStrict authority
  length text `seq` pure ()
  pure [gadget | line <- lines text, Just gadget <- [gadgetOnLine line]]

gadgetOnLine :: String -> Maybe String
gadgetOnLine line = case words line of
  ("gadget" : gadget : _) | not ("#" `isPrefixOf` line) -> Just gadget
  _ -> Nothing

restoreBootstrapTools :: FilePath -> FilePath -> IO ()
restoreBootstrapTools absoluteRoot copy = do
  RW.putStrLn "ship: restore portable bootstrap tools"
  forM_ bootstrapFiles $ \relative -> do
    requireFile ("missing bootstrap tool " ++ relative) (absoluteRoot </> relative)
    createDirectoryIfMissing True (takeDirectory (copy </> relative))
    copyFile (absoluteRoot </> relative) (copy </> relative)
  forM_ bootstrapRequiredDirs $ \relative -> do
    requireDir ("missing bootstrap metadata " ++ relative) (absoluteRoot </> relative)
    copyTree [] [] (absoluteRoot </> relative) (copy </> relative)
  forM_ bootstrapOptionalDirs $ \relative -> do
    present <- doesDirectoryExist (absoluteRoot </> relative)
    when present (copyTree [] [] (absoluteRoot </> relative) (copy </> relative))

topLevelPreviousDirs :: FilePath -> IO [FilePath]
topLevelPreviousDirs copy = do
  entries <- listDirectory copy
  present <- filterM (doesDirectoryExist . (copy </>)) entries
  pure [copy </> entry | entry <- present, "-prev" `isSuffixOf` entry]

removeStaged :: FilePath -> FilePath -> IO ()
removeStaged copy path = do
  present <- doesDirectoryExist path
  when present $ do
    RW.putStrLn ("ship: remove directory " ++ makeRelative copy path)
    removeDirectoryRecursive path

requireFile :: String -> FilePath -> IO ()
requireFile message path = do
  present <- doesFileExist path
  unless present (fail ("ship: " ++ message))

requireDir :: String -> FilePath -> IO ()
requireDir message path = do
  present <- doesDirectoryExist path
  unless present (fail ("ship: " ++ message))

safeRemoveDir :: FilePath -> IO ()
safeRemoveDir path = removeDirectoryRecursive path `catch` \(_ :: SomeException) -> pure ()

safeRemoveFile :: FilePath -> IO ()
safeRemoveFile path = removeFile path `catch` \(_ :: SomeException) -> pure ()

freshStageDir :: FilePath -> String -> IO FilePath
freshStageDir temp name = go (0 :: Int)
  where
    go n = do
      let candidate = temp </> (name ++ ".ship." ++ show n)
      present <- doesDirectoryExist candidate
      if present then go (n + 1) else createDirectory candidate >> pure candidate

-- | Keep a clean report visually inside the gadget line above it.
indentReport :: String -> String
indentReport = unlines . map ("    " ++) . lines

runTool :: FilePath -> [String] -> IO ()
runTool program args = do
  code <- Cmd.withCreateProcess (Cmd.proc program args) (\_ _ _ handle -> Cmd.waitForProcess handle)
  case code of
    ExitSuccess -> pure ()
    ExitFailure rc -> fail (takeFileName program ++ " failed with exit code " ++ show rc)
