module GizmoRuntime.InstallFreshness where

import Control.Monad
import Data.List
import Data.Ord
import Data.Time.Clock
import GizmoRuntime.Model
import System.Directory
import System.FilePath
import System.Info
import System.IO

data FreshnessResult = FreshnessResult
  { freshnessGadget :: String,
    freshnessBins :: [BinFreshness]
  }
  deriving (Eq, Show)

data BinFreshness
  = BinFresh {bfName :: String, bfArtifact :: FilePath, bfArtifactTime :: UTCTime, bfNewestSource :: FilePath, bfSourceTime :: UTCTime}
  | BinMissing {bfName :: String, bfExpected :: FilePath}
  | BinStale {bfName :: String, bfArtifact :: FilePath, bfArtifactTime :: UTCTime, bfNewestSource :: FilePath, bfSourceTime :: UTCTime}
  deriving (Eq, Show)

checkInstallFreshness :: Gizmo -> Gadget -> IO FreshnessResult
checkInstallFreshness g gadget = do
  let name = unGadgetName (gadgetName gadget)
      bins = gadgetExposedBins gadget
  checks <- mapM (checkBin g gadget) bins
  pure FreshnessResult {freshnessGadget = name, freshnessBins = checks}

checkBin :: Gizmo -> Gadget -> ExposedBin -> IO BinFreshness
checkBin g gadget exposed = do
  let exe = unExeName (exposedBinName exposed)
      binDir = resolveFromGizmo g (exposedBinPath exposed)
      artifact = artefactPath binDir exe
  exists <- doesFileExist artifact
  if not exists
    then pure BinMissing {bfName = exe, bfExpected = artifact}
    else do
      sourceDirs <- sourceDirsForExe gadget exe
      sources <- concat <$> mapM (sourceFilesUnder gadget) sourceDirs
      buildStamps <- verificationBuildStamps (gadgetRoot gadget) exe
      classifyExistingBin exe artifact (sources ++ buildStamps)

-- | Freshness is evidence that this tree built this artefact, not merely that
-- the artefact is newer than something.
--
-- With no sources and no verification stamp there is no evidence at all, and
-- treating that as fresh certified binaries that had never been built here. A
-- copied collection satisfies it trivially: copying makes every artefact newer
-- than every source, so a tree that cannot compile still reports fresh and the
-- installer skips it. That is what hid an unsatisfiable junction for an entire
-- working session, until an uninstall finally forced a real build.
--
-- No evidence is therefore stale. The cost is one genuine build, after which the
-- verification stamp exists and freshness means something.
classifyExistingBin :: String -> FilePath -> [FilePath] -> IO BinFreshness
classifyExistingBin exe artifact freshnessInputs = do
  artTime <- getModificationTime artifact
  if null freshnessInputs
    then
      pure
        BinStale
          { bfName = exe,
            bfArtifact = artifact,
            bfArtifactTime = artTime,
            bfNewestSource = "(unverified: no source files or build stamp discovered)",
            bfSourceTime = artTime
          }
    else do
      (inputPath, inputTime) <- newestFile freshnessInputs
      pure
        ( if artTime >= inputTime
            then
              BinFresh
                { bfName = exe,
                  bfArtifact = artifact,
                  bfArtifactTime = artTime,
                  bfNewestSource = inputPath,
                  bfSourceTime = inputTime
                }
            else
              BinStale
                { bfName = exe,
                  bfArtifact = artifact,
                  bfArtifactTime = artTime,
                  bfNewestSource = inputPath,
                  bfSourceTime = inputTime
                }
        )

verificationBuildStamps :: FilePath -> String -> IO [FilePath]
verificationBuildStamps gadgetRootPath exe = do
  let root = gadgetRootPath </> ".wires-verification" </> exe
  exists <- doesDirectoryExist root
  if exists then findBuildStamps root else pure []

findBuildStamps :: FilePath -> IO [FilePath]
findBuildStamps root = do
  entries <- listDirectory root
  nested <- forM entries $ \entry -> do
    let path = root </> entry
    isDir <- doesDirectoryExist path
    isFile <- doesFileExist path
    if isDir
      then findBuildStamps path
      else
        if isFile && entry == "build.stamp"
          then pure [path]
          else pure []
  pure (concat nested)

sourceDirsForExe :: Gadget -> String -> IO [FilePath]
sourceDirsForExe gadget exe = do
  let projects = normalise (gadgetRoot gadget </> "projects")
  exists <- doesDirectoryExist projects
  cabalDirs <-
    if exists
      then exeSourceDirsFromProjects projects exe
      else pure []
  let packageDirs = matchingPackageDirs gadget exe
  pure (nubPaths (cabalDirs ++ packageDirs))

matchingPackageDirs :: Gadget -> String -> [FilePath]
matchingPackageDirs gadget exe =
  let matching =
        [ resolvePackageDir gadget pkg
        | pkg <- gadgetExposedPackages gadget,
          unPackageName (exposedPackageName pkg) == exe
        ]
   in if null matching
        then map (resolvePackageDir gadget) (gadgetExposedPackages gadget)
        else matching

exeSourceDirsFromProjects :: FilePath -> String -> IO [FilePath]
exeSourceDirsFromProjects projects exe = do
  cabals <- findCabalFiles projects
  matched <- filterM (\cabal -> exeDefinedInCabal cabal exe) cabals
  dirGroups <- mapM (sourceDirsForExeCabal exe) matched
  pure (nubPaths (concat dirGroups))

findCabalFiles :: FilePath -> IO [FilePath]
findCabalFiles root = go root
  where
    go dir = do
      entries <- listDirectory dir
      files <-
        filterM
          (\entry -> doesFileExist (dir </> entry) >>= \isFile -> pure (isFile && ".cabal" `isSuffixOf` entry))
          entries
      dirs <-
        filterM
          (\entry -> doesDirectoryExist (dir </> entry) >>= \isDir -> pure (isDir && entry /= "dist-newstyle"))
          entries
      nested <- concat <$> mapM (\d -> go (dir </> d)) dirs
      pure (map (dir </>) files ++ nested)

exeDefinedInCabal :: FilePath -> String -> IO Bool
exeDefinedInCabal cabal exe =
  readFile cabal >>= pure . any (sectionMatches exe) . cabalSections
  where
    sectionMatches name (CabalSection kind sectionName _) =
      kind == "executable" && sectionName == name

sourceDirsForExeCabal :: String -> FilePath -> IO [FilePath]
sourceDirsForExeCabal exe cabal = do
  text <- readFile cabal
  let packageDir = takeDirectory cabal
      dirs = relativeSourceDirsForExe (cabalSections text) exe
  pure (nubPaths (map (packageDir </>) dirs))

relativeSourceDirsForExe :: [CabalSection] -> String -> [String]
relativeSourceDirsForExe sections exe =
  let exeSection = [s | s <- sections, let CabalSection k n _ = s, k == "executable", n == exe]
      libSection = [s | s <- sections, let CabalSection k _ _ = s, k == "library"]
      dirs =
        concatMap sectionSourceDirs exeSection
          ++ concatMap sectionSourceDirs libSection
   in if null dirs then ["."] else dirs

takeBaseName :: FilePath -> String
takeBaseName = dropExtension . takeFileName

data CabalSection = CabalSection String String [String]

cabalSections :: String -> [CabalSection]
cabalSections text = parseSections (lines text)
  where
    parseSections [] = []
    parseSections (l : ls) =
      case trimSpaces l of
        "" -> parseSections ls
        ('#' : _) -> parseSections ls
        line ->
          case words line of
            [kind] | kind `elem` sectionKinds ->
              let (body, rest) = collectBody ls
               in CabalSection kind "" body : parseSections rest
            (kind : name : _) | kind `elem` sectionKinds ->
              let (body, rest) = collectBody ls
               in CabalSection kind name body : parseSections rest
            _ -> parseSections ls
    sectionKinds = ["executable", "library", "test-suite"]
    collectBody [] = ([], [])
    collectBody (l : ls) =
      case trimSpaces l of
        "" ->
          case peekSubstantive ls of
            Nothing -> ([], ls)
            Just next | isIndentedLine next -> collectBody ls
            Just _ -> ([], ls)
        ('#' : _) -> let (b, r) = collectBody ls in (l : b, r)
        line ->
          case words line of
            [k] | k `elem` sectionKinds -> ([], l : ls)
            (k : _) | k `elem` sectionKinds -> ([], l : ls)
            _ -> let (b, r) = collectBody ls in (l : b, r)
    peekSubstantive [] = Nothing
    peekSubstantive (l : ls) =
      case trimSpaces l of
        "" -> peekSubstantive ls
        ('#' : _) -> peekSubstantive ls
        _ -> Just l
    isIndentedLine l =
      case l of
        (' ' : _) -> True
        ('\t' : _) -> True
        _ -> False

sectionSourceDirs :: CabalSection -> [String]
sectionSourceDirs (CabalSection _ _ body) =
  [ unwords (drop 1 (words (trimSpaces line)))
  | line <- body,
    "hs-source-dirs" `isPrefixOf` trimSpaces line
  ]

-- Exported for contract tests.
exeSourceDirsFromCabal :: String -> String -> [String]
exeSourceDirsFromCabal cabalText exe = relativeSourceDirsForExe (cabalSections cabalText) exe

resolvePackageDir :: Gadget -> ExposedPackage -> FilePath
resolvePackageDir gadget pkg = normalise (gadgetRoot gadget </> exposedPackagePath pkg)

sourceFilesUnder :: Gadget -> FilePath -> IO [FilePath]
sourceFilesUnder gadget root = do
  exists <- doesDirectoryExist root
  if not exists then pure [] else go root
  where
    go dir = do
      entries <- listDirectory dir
      out <- forM entries $ \entry -> do
        let path = dir </> entry
        isDir <- doesDirectoryExist path
        isFile <- doesFileExist path
        if isDir && entry /= "dist-newstyle" && entry /= "bin"
          then go path
          else
            if isFile && (".hs" `isSuffixOf` entry || ".cabal" `isSuffixOf` entry)
              then pure [relPath path]
              else pure []
      pure (concat out)
    relPath path = normalise path

newestFile :: [FilePath] -> IO (FilePath, UTCTime)
newestFile paths = do
  times <- mapM (\p -> getModificationTime p >>= \t -> pure (p, t)) paths
  pure (maximumBy (comparing snd) times)

checkBinFreshness :: Gizmo -> Gadget -> String -> IO BinFreshness
checkBinFreshness g gadget exe =
  case [b | b <- gadgetExposedBins gadget, unExeName (exposedBinName b) == exe] of
    [exposed] -> checkBin g gadget exposed
    [] -> fail ("no exposed bin " ++ exe ++ " for gadget " ++ unGadgetName (gadgetName gadget))
    _ -> fail ("ambiguous exposed bin " ++ exe)

freshnessNeedsRefresh :: FreshnessResult -> Bool
freshnessNeedsRefresh result = any needsRefresh (freshnessBins result)
  where
    needsRefresh BinFresh {} = False
    needsRefresh _ = True

binNeedsRefresh :: BinFreshness -> Bool
binNeedsRefresh BinFresh {} = False
binNeedsRefresh _ = True

renderBinFreshnessLine :: BinFreshness -> String
renderBinFreshnessLine b@BinFresh {} = renderFreshLine b
renderBinFreshnessLine b@BinStale {} = renderStaleLine b
renderBinFreshnessLine b@BinMissing {} = renderMissingLine b

staleArtifactsToRemove :: FreshnessResult -> [FilePath]
staleArtifactsToRemove result =
  [ bfArtifact b | b@BinStale {} <- freshnessBins result ]

removeStaleArtifacts :: FreshnessResult -> IO ()
removeStaleArtifacts result =
  mapM_ removeIfExists (staleArtifactsToRemove result)
  where
    removeIfExists path = do
      exists <- doesFileExist path
      when exists (removeFile path)

renderInstallFreshnessBrief :: FreshnessResult -> String
renderInstallFreshnessBrief result =
  let gadget = freshnessGadget result
      bins = freshnessBins result
      stale = [b | b@BinStale {} <- bins]
      missing = [b | b@BinMissing {} <- bins]
      fresh = [b | b@BinFresh {} <- bins]
   in case (stale, missing) of
        ([], []) ->
          "fresh: "
            ++ gadget
            ++ case length fresh of
                 0 -> " (no install artefacts)\n"
                 n -> " (" ++ show n ++ " artefact(s))\n"
        _ -> renderInstallFreshness result ++ "\n"

renderInstallFreshness :: FreshnessResult -> String
renderInstallFreshness result =
  let gadget = freshnessGadget result
      bins = freshnessBins result
      stale = [b | b@BinStale {} <- bins]
      missing = [b | b@BinMissing {} <- bins]
      fresh = [b | b@BinFresh {} <- bins]
   in case (stale, missing) of
        ([], []) ->
          unlines
            ( [ "install freshness: ok - checked "
                  ++ show (length fresh)
                  ++ " installed artefact(s) for "
                  ++ gadget
                  ++ "; all postdate corresponding source"
              ]
                ++ map renderFreshLine fresh
            )
        _ ->
          unlines
            ( [ "install freshness: STALE or INCOMPLETE for " ++ gadget ++ ":"
              ]
                ++ map renderStaleLine stale
                ++ map renderMissingLine missing
                ++ map renderFreshLine fresh
            )

renderFreshLine :: BinFreshness -> String
renderFreshLine BinFresh {bfName = n, bfArtifact = a, bfNewestSource = s} =
  "  " ++ n ++ ": ok  " ++ takeFileName a ++ "  newest source " ++ s
renderFreshLine _ = ""

renderStaleLine :: BinFreshness -> String
renderStaleLine BinStale {bfName = n, bfArtifact = a, bfArtifactTime = at, bfNewestSource = s, bfSourceTime = st} =
  "  "
    ++ n
    ++ ": STALE  "
    ++ takeFileName a
    ++ "  ("
    ++ show at
    ++ ") predates "
    ++ s
    ++ "  ("
    ++ show st
    ++ ")"
renderStaleLine _ = ""

renderMissingLine :: BinFreshness -> String
renderMissingLine BinMissing {bfName = n, bfExpected = p} =
  "  " ++ n ++ ": MISSING  expected " ++ p
renderMissingLine _ = ""

artefactPath :: FilePath -> String -> FilePath
artefactPath binDir exe =
  let base = binDir </> exe
   in if isWindowsHost && null (takeExtension base) then base ++ ".exe" else base

isWindowsHost :: Bool
isWindowsHost = os == "mingw32"

nubPaths :: [FilePath] -> [FilePath]
nubPaths = foldr (\p acc -> if normalise p `elem` map normalise acc then acc else p : acc) []

trimSpaces :: String -> String
trimSpaces = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')