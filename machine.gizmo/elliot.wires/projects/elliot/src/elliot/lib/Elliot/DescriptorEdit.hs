module Elliot.DescriptorEdit where

import Control.Exception
import Data.Char
import Robocop.HsText
import Data.List
import Robocop.ModuleTransfer.Patch
import System.Directory
import System.FilePath
import System.IO

descriptorDependencyPatch :: String -> FilePath -> FilePath -> String -> String -> String -> IO String
descriptorDependencyPatch agent repoRoot packageRoot descriptor operation dependency =
  case descriptorFile descriptor of
    Left err -> pure err
    Right file ->
      case validateDependency dependency of
        Left err -> pure err
        Right () -> editDescriptor agent repoRoot packageRoot file "depends:" operation dependency

descriptorExposedModulePatch :: String -> FilePath -> FilePath -> String -> String -> IO String
descriptorExposedModulePatch agent repoRoot packageRoot operation moduleName =
  case validateModuleName moduleName of
    Left err -> pure err
    Right () -> editDescriptor agent repoRoot packageRoot "package.nut" "exposes:" operation moduleName

cogDescriptorEdits :: IO String
cogDescriptorEdits = do
  temp <- getTemporaryDirectory
  bracket (createFixture temp) removePathForcibly verifyFixture

createFixture :: FilePath -> IO FilePath
createFixture temp = do
  (root, handle) <- openTempFile temp "elliot-descriptor-"
  hClose handle
  removeFile root
  createDirectory root
  writeFile
    (root </> "package.nut")
    "name: sample\ndepends:\n  base-lib\nexposes:\n  Sample\ngo-is: Sample.go\n"
  writeFile
    (root </> "package.cog")
    "test-suite: sample-cog\ntype: exitcode-stdio-1.0\nmain-is: CogMain.hs\nsource-dirs:\n  cog\ndepends:\n"
  pure root

verifyFixture :: FilePath -> IO String
verifyFixture root = do
  addCog <- descriptorDependencyPatch "cog" root root "cog" "add" "directory"
  removeNut <- descriptorDependencyPatch "cog" root root "nut" "remove" "base-lib"
  addExpose <- descriptorExposedModulePatch "cog" root root "add" "Sample.More"
  removeExpose <- descriptorExposedModulePatch "cog" root root "remove" "Sample"
  if all descriptorPatchValid [addCog, removeNut, addExpose, removeExpose]
      && "  directory\\n" `isInfixOf` addCog
      && not ("  base-lib\\n" `isInfixOf` removeNut)
      && "  Sample.More\\n" `isInfixOf` addExpose
      && not ("  Sample\\n" `isInfixOf` removeExpose)
    then pure "cog-descriptor-edits: ok"
    else pure "cog-descriptor-edits: failed"

descriptorPatchValid :: String -> Bool
descriptorPatchValid patch =
  "LS_DESCRIPTOR_EDIT_V1" `isInfixOf` patch
    && "\"format\": \"LS_FORK_JSON_PATCH_V1\"" `isInfixOf` patch

editDescriptor :: String -> FilePath -> FilePath -> FilePath -> String -> String -> String -> IO String
editDescriptor agent repoRoot packageRoot file section operation entry = do
  let root = resolvePath repoRoot packageRoot
      path = root </> file
  exists <- doesFileExist path
  if not exists
    then pure ("descriptor-edit: file not found: " ++ path)
    else do
      original <- readStrict path
      case editSection section operation entry original of
        Left err -> pure err
        Right updated ->
          case repoPath repoRoot path of
            Left err -> pure err
            Right relative ->
              pure (renderPatch agent ("descriptor " ++ operation ++ " " ++ entry) relative updated)

descriptorFile :: String -> Either String FilePath
descriptorFile "nut" = Right "package.nut"
descriptorFile "cog" = Right "package.cog"
descriptorFile other = Left ("descriptor-edit: expected nut or cog, got: " ++ other)

editSection :: String -> String -> String -> String -> Either String String
editSection section "add" entry text =
  Right (addSectionEntry section entry text)
editSection section "remove" entry text =
  Right (removeSectionEntry section entry text)
editSection _ operation _ _ =
  Left ("descriptor-edit: expected add or remove, got: " ++ operation)

addSectionEntry :: String -> String -> String -> String
addSectionEntry section entry text
  | trimBlock entry `elem` map trimBlock (sectionValues section rows) = text
  | otherwise = unlines (insertEntry section ("  " ++ entry) rows)
  where
    rows = lines text

removeSectionEntry :: String -> String -> String -> String
removeSectionEntry section entry text =
  unlines (removeEntry section (trimBlock entry) (lines text))

insertEntry :: String -> String -> [String] -> [String]
insertEntry section entry rows =
  case break ((== section) . trimBlock) rows of
    (_, []) -> rows ++ [section, entry]
    (before, heading : after) -> before ++ heading : entry : after

removeEntry :: String -> String -> [String] -> [String]
removeEntry section entry rows =
  case break ((== section) . trimBlock) rows of
    (_, []) -> rows
    (before, heading : after) ->
      let (body, rest) = span sectionLine after
       in before ++ heading : filter ((/= entry) . trimBlock) body ++ rest

sectionValues :: String -> [String] -> [String]
sectionValues section rows =
  case dropWhile ((/= section) . trimBlock) rows of
    [] -> []
    _ : after -> takeWhile sectionLine after

sectionLine :: String -> Bool
sectionLine [] = True
sectionLine (' ' : _) = True
sectionLine ('\t' : _) = True
sectionLine _ = False

validateDependency :: String -> Either String ()
validateDependency value
  | not (null value) && all validDependencyChar value = Right ()
  | otherwise = Left ("descriptor-edit: invalid dependency: " ++ value)

validDependencyChar :: Char -> Bool
validDependencyChar value =
  isAlphaNum value || value `elem` "-_.'"

validateModuleName :: String -> Either String ()
validateModuleName name
  | not (null parts) && all validModulePart parts = Right ()
  | otherwise = Left ("descriptor-edit: invalid module name: " ++ name)
  where
    parts = splitDot name

validModulePart :: String -> Bool
validModulePart (first : rest) = isUpper first && all validModuleChar rest
validModulePart [] = False

validModuleChar :: Char -> Bool
validModuleChar value =
  isAlphaNum value || value == '_' || value == '\''

resolvePath :: FilePath -> FilePath -> FilePath
resolvePath root path =
  normalise (if isAbsolute path then path else root </> path)

repoPath :: FilePath -> FilePath -> Either String FilePath
repoPath root path =
  let relative = makeRelative (normalise root) (normalise path)
   in if safeRelative relative
        then Right relative
        else Left ("descriptor-edit: path not under repo root: " ++ path)

safeRelative :: FilePath -> Bool
safeRelative path =
  not (isAbsolute path)
    && not (null segments)
    && all safeSegment segments
  where
    segments = splitDirectories (normalise path)

safeSegment :: String -> Bool
safeSegment segment =
  not (null segment) && segment /= "." && segment /= ".."

splitDot :: String -> [String]
splitDot [] = []
splitDot value =
  let (before, rest) = break (== '.') value
   in before : splitRest rest

splitRest :: String -> [String]
splitRest [] = []
splitRest (_ : rest) = splitDot rest

renderPatch :: String -> String -> FilePath -> String -> String
renderPatch agent title path content =
  unlines
    [ "{",
      "  \"format\": \"LS_FORK_JSON_PATCH_V1\",",
      "  \"agent\": " ++ jsonString agent ++ ",",
      "  \"title\": " ++ jsonString title ++ ",",
      "  \"semantic\": \"LS_DESCRIPTOR_EDIT_V1\",",
      "  \"files\": [",
      "    {\"op\": \"upsert\", \"path\": "
        ++ jsonString path
        ++ ", \"content\": "
        ++ jsonString content
        ++ "}",
      "  ]",
      "}"
    ]

readStrict :: FilePath -> IO String
readStrict path = do
  content <- readFile path
  length content `seq` pure content

