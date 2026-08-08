module Robocop.ModuleTransfer.Build where

import Control.Exception
import Robocop.HsText
import Robocop.ModuleTransfer.Parse
import Robocop.ModuleTransfer.Select
import Robocop.ModuleTransfer.Types
import Robocop.ReadWriteAndType (fileTextBody, readFileText)
import System.Directory
import System.FilePath
import System.IO

buildTransferPlan :: FilePath -> FilePath -> String -> String -> String -> [String] -> Either String TransferPlan
buildTransferPlan sourcePath targetPath sourceText _targetText targetModule selectors =
  resolveSelectors sourceText selectors >>= \bindings ->
    let sourceModule = parseModuleHeader sourceText
     in Right
          TransferPlan
            { planSourceFile = sourcePath,
              planTargetFile = targetPath,
              planSourceModule = sourceModule,
              planTargetModule = targetModule,
              planActions = map (actionFromSpan sourcePath targetPath sourceModule targetModule) bindings,
              planTargetImports = importsForMovedText sourceText (concatMap bindingText bindings),
              planCallSites = [],
              planCallSiteRoot = ""
            }

-- | Which of the source module's imports the moved bindings need.
--
-- Import shielding is not permitted in this codebase, so every import is
-- whole-module and there is no import list to consult. A qualified import is
-- carried when its alias is actually referenced by the moved text. An
-- unqualified import is carried unconditionally, because without an export list
-- there is no way to tell which of its names the moved code depends on, and a
-- redundant import is a warning whereas a missing one will not compile.
importsForMovedText :: String -> String -> [String]
importsForMovedText sourceText movedText =
  [ line
  | line <- lines sourceText,
    isImportStatement line,
    importIsNeeded (trimLine line) movedText
  ]

isImportStatement :: String -> Bool
isImportStatement line = "import " `prefixOf` trimLine line

importIsNeeded :: String -> String -> Bool
importIsNeeded importLine movedText =
  case importAlias importLine of
    Nothing -> True
    Just alias -> (alias ++ ".") `isInfixOfText` movedText

-- | The name moved code would qualify with: an explicit "as" alias when present,
-- otherwise the module name itself for a qualified import.
importAlias :: String -> Maybe String
importAlias importLine =
  case words importLine of
    ("import" : "qualified" : rest) -> Just (aliasFromRest rest)
    _ -> Nothing
  where
    aliasFromRest rest =
      case break (== "as") rest of
        (_, "as" : alias : _) -> alias
        (moduleName : _, _) -> moduleName
        _ -> ""

isInfixOfText :: String -> String -> Bool
isInfixOfText needle haystack =
  any (needle `prefixOf`) (tailsOf haystack)
  where
    tailsOf [] = [[]]
    tailsOf xs@(_ : rest) = xs : tailsOf rest

actionFromSpan :: FilePath -> FilePath -> String -> String -> BindingSpan -> TransferAction
actionFromSpan sourcePath targetPath sourceModule targetModule binding =
  TransferAction
    { actionKind = MoveBinding,
      actionSymbol = bindingName binding,
      actionSourceModule = sourceModule,
      actionSourceFile = sourcePath,
      actionTargetModule = targetModule,
      actionTargetFile = targetPath,
      actionStartLine = bindingStartLine binding,
      actionEndLine = bindingEndLine binding,
      actionLineCount = bindingEndLine binding - bindingStartLine binding + 1,
      actionText = bindingText binding
    }

readPathText :: FilePath -> IO (Either String String)
readPathText path = do
  exists <- doesFileExist path
  if exists
    then Right . fileTextBody <$> readFileText path
    else pure (Left ("module-transfer: file not found: " ++ path))

readPathTextOptional :: FilePath -> IO String
readPathTextOptional path = do
  result <- readPathText path
  pure (either (const "") id result)

auditLineLimit :: FilePath -> String -> String
auditLineLimit path text =
  unlines
    [ "hs-line-audit:",
      "  file: " ++ path,
      "  lines: " ++ show (lineCount text),
      "  limit: " ++ show maxHsLines,
      "  status: " ++ lineStatus (lineCount text)
    ]

lineStatus :: Int -> String
lineStatus n
  | n <= maxHsLines = "ok"
  | otherwise = "over-limit"

-- | Where a transferred module lands.
--
-- Without an explicit destination the target stays inside the source package's
-- own source root, which is the right default for rearranging modules within a
-- package. Moving a module to a different package is a distinct operation and
-- the destination root must be named, because the package container is not
-- something this layer may infer -- packages are owned above this code, and
-- guessing a sibling root would silently cross a boundary that may not be
-- junctioned.
defaultTargetPath :: FilePath -> String -> FilePath
defaultTargetPath = targetPathInto Nothing

targetPathInto :: Maybe FilePath -> FilePath -> String -> FilePath
targetPathInto destinationRoot sourcePath targetModule =
  case destinationRoot of
    Just root -> root </> mapModuleToPath targetModule
    Nothing -> libRootFromSource sourcePath </> mapModuleToPath targetModule

libRootFromSource :: FilePath -> FilePath
libRootFromSource sourcePath =
  let fileDir = takeDirectory sourcePath
      go path
        | takeFileName path == "lib" = path
        | takeDirectory path == path = fileDir
        | otherwise = go (takeDirectory path)
   in go fileDir

mapModuleToPath :: String -> FilePath
mapModuleToPath moduleName =
  case break (== '.') moduleName of
    (top, '.' : rest) -> top </> mapModuleToPath rest
    (top, _) -> top ++ ".hs"
