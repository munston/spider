module Wires.GofurAdvance where

import Data.Char
import Data.List
import System.Directory
import System.FilePath
import qualified Folders.Routes as Routes
import qualified Garrage
import qualified Garrage.Descriptor as Descriptor
import qualified Gofur.Install as GofurInstall
import qualified Gofur.Codegen as Codegen
import qualified Wires.Object as Object

-- | Cog drift detection: cogs are generated artifacts and must match the
-- render of their go-is verifiedRoutes exactly. Returns (hard, advisory)
-- findings per wires root. Hard: a marker-carrying generated cog whose text
-- differs from the render — hand-edited or stale after a route change; fix
-- with wires --advance-cog. Advisory: legacy cogs not yet generated from a
-- go-is surface.
checkCogDrift :: FilePath -> IO ([String], [String])
checkCogDrift root = do
  packages <- readWireProjectPackagesLocal (root </> "projects" </> "wire.project")
  results <- mapM (cogDriftForPackage root) packages
  pure (concatMap fst results, concatMap snd results)

cogDriftForPackage :: FilePath -> FilePath -> IO ([String], [String])
cogDriftForPackage root packageRelative = do
  let packageDir = root </> "projects" </> normalise packageRelative
      cogMain = packageDir </> "cog" </> "CogMain.hs"
      nutPath = packageDir </> "package.nut"
      packageName = takeFileName packageDir
  cogExists <- doesFileExist cogMain
  if not cogExists
    then pure ([], [])
    else do
      text <- readFileStrict cogMain
      let marked = case lines text of
            (firstLine : _) -> "generated-by: gofur codegen" `isInfixOf` firstLine
            [] -> False
      nutExists <- doesFileExist nutPath
      goTarget <-
        if not nutExists
          then pure Nothing
          else do
            nutText <- readFileStrict nutPath
            pure (Descriptor.parseField "go-is:" nutText)
      case goTarget of
        Nothing ->
          pure ([], [packageRelative ++ ": cog exists without go-is (migrate to a generated cog)"])
        Just _ -> do
          goModule <- readGoModuleName packageDir nutPath packageName
          routes <- readCogRoutes packageDir nutPath
          let expected = Codegen.renderCogMain goModule [] routes
          if text == expected
            then pure ([], [])
            else
              if marked
                then pure ([packageRelative ++ ": cog/CogMain.hs differs from its go-is render (hand-edited or stale; run wires --advance-cog)"], [])
                else pure ([], [packageRelative ++ ": cog not generated from go-is routes (migrate, then wires --advance-cog)"])

readWireProjectPackagesLocal :: FilePath -> IO [FilePath]
readWireProjectPackagesLocal path = do
  exists <- doesFileExist path
  if not exists
    then pure []
    else do
      text <- readFileStrict path
      let rest = drop 1 (dropWhile ((/= "packages:") . trimLocal) (lines text))
          body = takeWhile (\l -> null (trimLocal l) || isSpace (head (l ++ " "))) rest
      pure [trimLocal l | l <- body, not (null (trimLocal l))]
  where
    trimLocal = dropWhile isSpace . reverse . dropWhile isSpace . reverse

advanceGofurPackageToWires :: FilePath -> FilePath -> IO String
advanceGofurPackageToWires root packageRelative = do
  let packageDir = root </> "projects" </> normalise packageRelative
  exists <- doesDirectoryExist packageDir
  if not exists
    then return ("wires gofur advance skipped: package path missing: " ++ packageRelative)
    else do
        -- Delegate to stage-owned advances in order.
        _ <- Garrage.advanceToNut root packageRelative
        _ <- GofurInstall.advanceToBolt root packageRelative
        _ <- ensureBoltFromNut root packageRelative
        cogResult <- advanceToCog root packageRelative
        return (unlines ["wires gofur advance ok", "package: " ++ packageRelative, cogResult])

readOrCreateNut :: FilePath -> FilePath -> IO String
readOrCreateNut garragePath nutPath = do
  nutExists <- doesFileExist nutPath
  if nutExists
    then readFileStrict nutPath
    else do
      garrageExists <- doesFileExist garragePath
      if not garrageExists
        then fail ("missing package.nut and package.garrage beside " ++ nutPath)
        else do
          garrageText <- readFileStrict garragePath
          return (Garrage.garrageToNut garrageText)

readFileStrict :: FilePath -> IO String
readFileStrict path = do
  text <- readFile path
  length text `seq` return text

renderCog :: String -> String
renderCog packageName =
  unlines
    [ "test-suite: " ++ Descriptor.cabalPackageName packageName ++ "-cog"
    , "type: exitcode-stdio-1.0"
    , "main-is: CogMain.hs"
    , "source-dirs:"
    , "  cog"
    , "depends:"
    ]

renderBolt :: [String] -> String
renderBolt depends =
  unlines ("depends:" : map ("  " ++) depends)

ensureBoltFromNut :: FilePath -> FilePath -> IO String
ensureBoltFromNut root packageRelative = do
  let packageDir = root </> "projects" </> normalise packageRelative
      nutPath = packageDir </> "package.nut"
      boltPath = packageDir </> "package.bolt"
      exeDir = packageDir </> "exe"
      packageName = takeFileName packageDir
  boltExists <- doesFileExist boltPath
  if boltExists
    then return ("wires kept existing package.bolt for " ++ packageRelative)
    else do
      nutExists <- doesFileExist nutPath
      if not nutExists
        then return ("wires skipped bolt: no package.nut for " ++ packageRelative)
        else do
          nutText <- readFileStrict nutPath
          case Descriptor.parseField "go-is:" nutText of
            Nothing ->
              return ("wires skipped bolt: no go-is in package.nut for " ++ packageRelative)
            Just goTarget -> do
              let target = Descriptor.splitGoTarget goTarget
                  moduleName = Descriptor.goTargetModule target
              createDirectoryIfMissing True exeDir
              writeFile (exeDir </> "Main.hs") (Codegen.renderGoMain moduleName False)
              writeFile boltPath (renderBolt [packageName])
              return ("wires wrote package.bolt and exe/Main.hs for " ++ packageRelative)

advanceToCog :: FilePath -> FilePath -> IO String
advanceToCog root packageRelative = do
  let packageDir = root </> "projects" </> normalise packageRelative
      boltPath = packageDir </> "package.bolt"
      nutPath = packageDir </> "package.nut"
      cogDir = packageDir </> "cog"
      cogMain = cogDir </> "CogMain.hs"
      packageName = takeFileName packageDir
      cogPath = packageDir </> "package.cog"
  boltExists <- doesFileExist boltPath
  if not boltExists
    then return ("wires skipped cog: no package.bolt for " ++ packageRelative)
    else do
      goModule <- readGoModuleName packageDir nutPath packageName
      routes <- readCogRoutes packageDir nutPath
      createDirectoryIfMissing True cogDir
      backup <- quarantineManualCog cogMain
      writeFile cogMain (Codegen.renderCogMain goModule [] routes)
      writeFile cogPath (renderCog packageName)
      return (unlines (["nut/built to cog for: " ++ packageRelative, "cog: " ++ takeFileName cogPath, "cogMain: " ++ takeFileName cogMain] ++ backup))

quarantineManualCog :: FilePath -> IO [String]
quarantineManualCog cogMain = do
  exists <- doesFileExist cogMain
  if not exists
    then return []
    else do
      text <- readFileStrict cogMain
      case lines text of
        firstLine : _
          | "generated-by: gofur codegen" `isInfixOf` firstLine ->
              return []
        _ -> do
          let backup = cogMain ++ ".temp-cog.txt"
          writeFile backup text
          return ["cog was manually implemented, removing the implementation to " ++ takeFileName backup ++ " and autogenerating the cog from the correct go-is routes now"]

readGoModuleName :: FilePath -> FilePath -> String -> IO String
readGoModuleName _packageDir nutPath fallback = do
  nutExists <- doesFileExist nutPath
  if not nutExists
    then return fallback
    else do
      nutText <- readFileStrict nutPath
      case Descriptor.parseField "go-is:" nutText of
        Nothing -> return fallback
        Just goTarget ->
          let target = Descriptor.splitGoTarget goTarget
          in return (Descriptor.goTargetModule target)

-- Read the package's verifiedRoutes from its go-is module so the generated cog
-- actually exercises them. Without this the cog is emitted with no routes and
-- degenerates into a vacuous `main = return ()`.
readCogRoutes :: FilePath -> FilePath -> IO [Routes.VerifiedRoute]
readCogRoutes packageDir nutPath = do
  nutExists <- doesFileExist nutPath
  if not nutExists
    then return []
    else do
      nutText <- readFileStrict nutPath
      case Descriptor.parseField "go-is:" nutText of
        Nothing -> return []
        Just goTarget -> do
          result <- Object.readRoutesForGoTarget packageDir goTarget
          case result of
            Left _ -> return []
            Right (routes, _optouts) -> return routes
