module GizmoRuntime.Composition where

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
  sourceText <- RW.readFileStrict sourceFile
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
    RW.writeFileTextAs sourceFile (unlines remainingLines)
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
          RW.trimTrailing chkT,
          RW.trimTrailing chkS,
          RW.trimTrailing collectionCheck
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
      authText <- RW.readFileStrict authority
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
  authText <- RW.readFileStrict authority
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
    text <- RW.readFileStrict authority
    let engine = primaryEngineFromCabalProject gadgetName (gadgetCabalProject gadget)
        wiresDir = takeFileName (normalise (gadgetRoot gadget))
        exposeLine = defaultExposeBinLine gadgetName engine wiresDir
        patched = insertAfterGadgetDecl gadgetName exposeLine (lines text)
    RW.writeFileTextAs authority (unlines patched)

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
      Just phaseRel -> do
        exists <- doesFileExist (absWires </> phaseRel)
        unless (installOnly && exists) $
          runGrantedProgram gizmo' gadget' (GadgetName gadgetName) gen ["--generate-buttons", absWires]
      Nothing ->
        runGrantedProgram gizmo' gadget' (GadgetName gadgetName) gen ["--generate-buttons", absWires]
  writeOnepushEndpoints auth gadgetName absWires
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
    text <- RW.readFileStrict seqPath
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
