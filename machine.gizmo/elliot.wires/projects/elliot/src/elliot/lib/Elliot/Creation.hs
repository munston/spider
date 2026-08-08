module Elliot.Creation where

import Control.Exception
import Data.Char
import Robocop.HsText
import Data.List
import Robocop.ModuleTransfer.Patch
import System.Directory
import System.FilePath
import System.IO

createPackagePatch :: String -> FilePath -> FilePath -> FilePath -> String -> String -> IO String
createPackagePatch agent repoRoot wiresRoot packagePath packageName moduleName =
  case validatePackageInput packagePath packageName moduleName of
    Left err -> pure err
    Right () -> do
      let wires = resolvePath repoRoot wiresRoot
          projects = wires </> "projects"
          wireProject = projects </> "wire.project"
          packageRoot = projects </> packagePath
      wireExists <- doesFileExist wireProject
      packageExists <- doesPathExist packageRoot
      if not wireExists
        then pure ("package-create: wire.project not found: " ++ wireProject)
        else if packageExists
          then pure ("package-create: package already exists: " ++ packageRoot)
          else do
            wireText <- readStrict wireProject
            case mapM (repoPath repoRoot) (creationPaths wireProject packageRoot moduleName) of
              Left err -> pure err
              Right paths ->
                pure
                  ( renderPatch
                      agent
                      ("create package " ++ packageName)
                      (zip paths (creationContents packagePath packageName moduleName wireText))
                  )

createModulePatch :: String -> FilePath -> FilePath -> String -> IO String
createModulePatch agent repoRoot packageRoot moduleName =
  case validateModuleName moduleName of
    Left err -> pure err
    Right () -> do
      let root = resolvePath repoRoot packageRoot
          nut = root </> "package.nut"
          source = root </> "lib" </> moduleFile moduleName
      nutExists <- doesFileExist nut
      sourceExists <- doesFileExist source
      if not nutExists
        then pure ("module-create: package.nut not found: " ++ nut)
        else if sourceExists
          then pure ("module-create: module already exists: " ++ source)
          else do
            nutText <- readStrict nut
            case mapM (repoPath repoRoot) [nut, source] of
              Left err -> pure err
              Right paths ->
                pure
                  ( renderPatch
                      agent
                      ("create module " ++ moduleName)
                      (zip paths [addSectionEntry "exposes:" moduleName nutText, moduleSource moduleName])
                  )

cogPackageModuleCreation :: IO String
cogPackageModuleCreation = do
  temp <- getTemporaryDirectory
  bracket (createFixture temp) removePathForcibly verifyFixture

createFixture :: FilePath -> IO FilePath
createFixture temp = do
  (root, handle) <- openTempFile temp "elliot-create-"
  hClose handle
  removeFile root
  createDirectory root
  createDirectoryIfMissing True (root </> "sample.wires" </> "projects")
  writeFile (root </> "sample.wires" </> "projects" </> "wire.project") "packages:\n"
  pure root

verifyFixture :: FilePath -> IO String
verifyFixture root = do
  packagePatch <- createPackagePatch "cog" root "sample.wires" "sample" "sample" "Sample"
  let packageRoot = root </> "sample.wires" </> "projects" </> "sample"
  createDirectoryIfMissing True packageRoot
  writeFile (packageRoot </> "package.nut") (packageNut "sample" "Sample")
  modulePatch <- createModulePatch "cog" root (makeRelative root packageRoot) "Sample.More"
  if packagePatchValid packagePatch && modulePatchValid modulePatch
    then pure "cog-package-module-creation: ok"
    else pure "cog-package-module-creation: failed"

packagePatchValid :: String -> Bool
packagePatchValid patch =
  all
    (`isInfixOf` patch)
    [ "LS_PACKAGE_CREATION_V1",
      "wire.project",
      "package.nut",
      "package.cog",
      "Sample.hs",
      "go-is: Sample.go"
    ]

modulePatchValid :: String -> Bool
modulePatchValid patch =
  all (`isInfixOf` patch) ["LS_PACKAGE_CREATION_V1", "Sample.More", "package.nut"]

creationPaths :: FilePath -> FilePath -> String -> [FilePath]
creationPaths wireProject packageRoot moduleName =
  [ wireProject,
    packageRoot </> "package.nut",
    packageRoot </> "package.cog",
    packageRoot </> "lib" </> moduleFile moduleName
  ]

creationContents :: FilePath -> String -> String -> String -> [String]
creationContents packagePath packageName moduleName wireText =
  [ addSectionEntry "packages:" (normalise packagePath) wireText,
    packageNut packageName moduleName,
    packageCog packageName,
    moduleSource moduleName
  ]

packageNut :: String -> String -> String
packageNut packageName moduleName =
  unlines
    [ "name: " ++ packageName,
      "depends:",
      "exposes:",
      "  " ++ moduleName,
      "go-is: " ++ moduleName ++ ".go"
    ]

packageCog :: String -> String
packageCog packageName =
  unlines
    [ "test-suite: " ++ packageName ++ "-cog",
      "type: exitcode-stdio-1.0",
      "main-is: CogMain.hs",
      "source-dirs:",
      "  cog",
      "depends:",
      "  " ++ packageName
    ]

moduleSource :: String -> String
moduleSource moduleName =
  unlines
    [ "module " ++ moduleName ++ " where",
      "",
      "data VerifiedRoute = VerifiedRoute",
      "  { routeOption :: String,",
      "    routeArgs :: [String],",
      "    routePrecog :: String",
      "  }",
      "",
      "data RouteOptout = RouteOptout",
      "  { routeOptoutOption :: String,",
      "    routeOptoutReason :: String",
      "  }",
      "",
      "go :: String -> [String] -> IO String",
      "go option _ = pure option",
      "",
      "verifiedRoutes :: [VerifiedRoute]",
      "verifiedRoutes = []",
      "",
      "routeOptouts :: [RouteOptout]",
      "routeOptouts = []"
    ]

addSectionEntry :: String -> String -> String -> String
addSectionEntry section entry text
  | normalized `elem` map trimBlock (sectionValues section rows) = text
  | otherwise = unlines (insertEntry section ("  " ++ entry) rows)
  where
    normalized = trimBlock entry
    rows = lines text

insertEntry :: String -> String -> [String] -> [String]
insertEntry section entry rows =
  case break ((== section) . trimBlock) rows of
    (_, []) -> rows ++ [section, entry]
    (before, heading : after) -> before ++ heading : entry : after

sectionValues :: String -> [String] -> [String]
sectionValues section rows =
  case dropWhile ((/= section) . trimBlock) rows of
    [] -> []
    _ : after -> takeWhile indented after

indented :: String -> Bool
indented (' ' : _) = True
indented ('\t' : _) = True
indented _ = False

validatePackageInput :: FilePath -> String -> String -> Either String ()
validatePackageInput packagePath packageName moduleName
  | not (safeRelative packagePath) = Left ("package-create: invalid package path: " ++ packagePath)
  | not (validPackageName packageName) = Left ("package-create: invalid package name: " ++ packageName)
  | otherwise = validateModuleName moduleName

validateModuleName :: String -> Either String ()
validateModuleName name
  | not (null parts) && all validModulePart parts = Right ()
  | otherwise = Left ("creation: invalid module name: " ++ name)
  where
    parts = splitDot name

validModulePart :: String -> Bool
validModulePart (first : rest) = isUpper first && all validModuleChar rest
validModulePart [] = False

validModuleChar :: Char -> Bool
validModuleChar value = isAlphaNum value || value == '_' || value == '\''

validPackageName :: String -> Bool
validPackageName [] = False
validPackageName values = all validPackageChar values

validPackageChar :: Char -> Bool
validPackageChar value = isAlphaNum value || value == '-' || value == '_'

safeRelative :: FilePath -> Bool
safeRelative path =
  not (isAbsolute path)
    && not (null segments)
    && all safeSegment segments
  where
    segments = splitDirectories (normalise path)

safeSegment :: String -> Bool
safeSegment segment = not (null segment) && segment /= "." && segment /= ".."

resolvePath :: FilePath -> FilePath -> FilePath
resolvePath root path = normalise (if isAbsolute path then path else root </> path)

repoPath :: FilePath -> FilePath -> Either String FilePath
repoPath root path =
  let relative = makeRelative (normalise root) (normalise path)
   in if safeRelative relative
        then Right relative
        else Left ("creation: path not under repo root: " ++ path)

moduleFile :: String -> FilePath
moduleFile name = joinPath (splitDot name) <.> "hs"

splitDot :: String -> [String]
splitDot [] = []
splitDot value =
  let (before, rest) = break (== '.') value
   in before : splitRest rest

splitRest :: String -> [String]
splitRest [] = []
splitRest (_ : rest) = splitDot rest

-- | Remove a module that has been emptied, and drop it from the descriptor.
--
-- A transfer moves bindings out but leaves the source module behind as a husk.
-- This completes the move. It refuses while the module still defines anything,
-- because deleting a module that still holds bindings destroys them -- the
-- bindings must be transferred first, and then this drops what remains.
deleteModulePatch :: String -> FilePath -> FilePath -> String -> IO String
deleteModulePatch agent repoRoot packageRoot moduleName =
  case validateModuleName moduleName of
    Left err -> pure err
    Right () -> do
      let root = resolvePath repoRoot packageRoot
          nut = root </> "package.nut"
          source = root </> "lib" </> moduleFile moduleName
      nutExists <- doesFileExist nut
      sourceExists <- doesFileExist source
      if not nutExists
        then pure ("module-delete: package.nut not found: " ++ nut)
        else
          if not sourceExists
            then pure ("module-delete: module not found: " ++ source)
            else do
              nutText <- readStrict nut
              body <- readStrict source
              let remaining = definedBindingNames body
              if not (null remaining)
                then
                  pure
                    ( "module-delete refused: "
                        ++ moduleName
                        ++ " still defines "
                        ++ show (length remaining)
                        ++ " binding(s): "
                        ++ unwords remaining
                        ++ "\n  transfer them out before deleting the module"
                    )
                else case mapM (repoPath repoRoot) [nut, source] of
                  Left err -> pure err
                  Right [nutRel, sourceRel] ->
                    pure
                      ( renderPatchWithDeletes
                          agent
                          ("delete module " ++ moduleName)
                          [(nutRel, dropSectionEntry "exposes:" moduleName nutText)]
                          [sourceRel]
                      )
                  Right _ -> pure "module-delete: unexpected path resolution"

-- | Top-level names a module still defines, ignoring the header and imports.
definedBindingNames :: String -> [String]
definedBindingNames body =
  nub
    [ name
    | row <- lines body,
      isTopLevelLine row,
      not (isSkippableTopLine row),
      let trimmed = trimLine row,
      not ("module " `prefixOf` trimmed),
      not ("import " `prefixOf` trimmed),
      trimmed /= "where",
      name <- take 1 (words trimmed)
    ]

dropSectionEntry :: String -> String -> String -> String
dropSectionEntry section entry text =
  unlines (go (lines text))
  where
    go [] = []
    go (row : rest)
      | trimBlock row == section = row : dropMatching rest
      | otherwise = row : go rest
    dropMatching [] = []
    dropMatching (row : rest)
      | trimBlock row == trimBlock entry = dropMatching rest
      | isSectionHeading row = row : go rest
      | otherwise = row : dropMatching rest
    isSectionHeading row =
      not (null (trimBlock row)) && last (trimBlock row) == ':'

renderPatchWithDeletes :: String -> String -> [(FilePath, String)] -> [FilePath] -> String
renderPatchWithDeletes agent title upserts deletes =
  unlines
    [ "{",
      "  \"format\": \"LS_FORK_JSON_PATCH_V1\",",
      "  \"agent\": " ++ jsonString agent ++ ",",
      "  \"title\": " ++ jsonString title ++ ",",
      "  \"semantic\": \"LS_PACKAGE_CREATION_V1\",",
      "  \"files\": [",
      intercalate ",\n" (map renderFile upserts ++ map renderDelete deletes),
      "  ]",
      "}"
    ]

renderDelete :: FilePath -> String
renderDelete path =
  replicate 4 ' ' ++ "{\"op\": \"delete\", \"path\": " ++ jsonString path ++ "}"

renderPatch :: String -> String -> [(FilePath, String)] -> String
renderPatch agent title files =
  unlines
    [ "{",
      "  \"format\": \"LS_FORK_JSON_PATCH_V1\"," ,
      "  \"agent\": " ++ jsonString agent ++ ",",
      "  \"title\": " ++ jsonString title ++ ",",
      "  \"semantic\": \"LS_PACKAGE_CREATION_V1\"," ,
      "  \"files\": [",
      intercalate ",\n" (map renderFile files),
      "  ]",
      "}"
    ]

renderFile :: (FilePath, String) -> String
renderFile (path, content) =
  "    {\"op\": \"upsert\", \"path\": "
    ++ jsonString path
    ++ ", \"content\": "
    ++ jsonString content
    ++ "}"

readStrict :: FilePath -> IO String
readStrict path = do
  content <- readFile path
  length content `seq` pure content

