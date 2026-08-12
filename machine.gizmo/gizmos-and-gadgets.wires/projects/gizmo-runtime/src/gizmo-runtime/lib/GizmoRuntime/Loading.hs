module GizmoRuntime.Loading where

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
import System.Directory
import System.Environment
import System.Exit
import System.IO
import System.FilePath
import qualified ReadWriteAndType as RW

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
  path == root || (root ++ "\\") `RW.prefixOf` path || (root ++ "/") `RW.prefixOf` path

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
