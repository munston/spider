module GizmoRuntime.Audit where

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
              actual <- RW.readFileStrict (artifactPath artifact)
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
      text <- RW.readFileStrict path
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
      case words (RW.trimTrailing row) of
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
    nextValue (r : _) = case words (RW.trimTrailing r) of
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
          text <- RW.readFileStrict path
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
    ( [root </> "onepush.bat", root </> "onepush.sh"]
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
  if exists then RW.readFileStrict path else pure ""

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
