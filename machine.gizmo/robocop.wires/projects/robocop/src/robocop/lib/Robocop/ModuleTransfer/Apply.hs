module Robocop.ModuleTransfer.Apply where

import Data.List
import Robocop.ModuleTransfer.Build
import Robocop.ModuleTransfer.Types
import qualified ReadWriteAndType as RW

data AppliedTransfer = AppliedTransfer
  { appliedSourcePath :: FilePath,
    appliedTargetPath :: FilePath,
    appliedSourceText :: String,
    appliedTargetText :: String,
    -- Consumer modules whose import of the source module has been redirected to
    -- the target. A move that leaves these untouched breaks every dependent, so
    -- they travel in the same patch and land atomically with the transfer.
    appliedConsumers :: [(FilePath, String)],
    appliedPlan :: TransferPlan
  }
  deriving (Eq, Show)

applyTransferPlan :: FilePath -> FilePath -> String -> String -> String -> [String] -> Either String AppliedTransfer
applyTransferPlan sourcePath targetPath sourceText targetText targetModule symbols =
  buildTransferPlan sourcePath targetPath sourceText targetText targetModule symbols
    >>= \plan ->
      Right
        AppliedTransfer
          { appliedSourcePath = sourcePath,
            appliedTargetPath = targetPath,
            appliedSourceText = removeActions (lines sourceText) (planActions plan),
            appliedTargetText = appendActions plan targetText,
            appliedConsumers = [],
            appliedPlan = plan
          }

-- | Redirect a consumer module's import of the source module to the target.
rewriteConsumerImport :: String -> String -> String -> String
rewriteConsumerImport sourceModule targetModule body =
  unlines (map redirect (lines body))
  where
    redirect line
      | isImportLine line, importedModule (RW.trimLine line) == sourceModule =
          replaceModuleName sourceModule targetModule line
      | otherwise = line

-- | The module an import statement names, ignoring "qualified" and any alias.
importedModule :: String -> String
importedModule statement =
  case words statement of
    ("import" : "qualified" : name : _) -> name
    ("import" : name : _) -> name
    _ -> ""

replaceModuleName :: String -> String -> String -> String
replaceModuleName from to line =
  case breakOnText from line of
    Nothing -> line
    Just (before, after) -> before ++ to ++ after

breakOnText :: String -> String -> Maybe (String, String)
breakOnText needle haystack = go [] haystack
  where
    go _ [] = Nothing
    go seen rest@(c : cs)
      | needle `RW.prefixOf` rest = Just (reverse seen, drop (length needle) rest)
      | otherwise = go (c : seen) cs

removeActions :: [String] -> [TransferAction] -> String
removeActions body actions =
  unlines (foldl removeRange body (sortRanges actions))
  where
    sortRanges = sortBy (\a b -> compare (actionEndLine b) (actionEndLine a))
    removeRange lines' action =
      let start = actionStartLine action
          end = actionEndLine action
       in take (start - 1) lines' ++ drop end lines'

appendActions :: TransferPlan -> String -> String
appendActions plan targetText =
  let chunks = map actionText (planActions plan)
      imports = planTargetImports plan
   in if null (RW.trimBlock targetText)
        then unlines (newModuleLines plan imports chunks)
        else unlines (injectIntoExisting (lines targetText) imports chunks)

newModuleLines :: TransferPlan -> [String] -> [String] -> [String]
newModuleLines plan imports chunks =
  [ "module " ++ planTargetModule plan ++ " where",
    ""
  ]
    ++ map importLine imports
    ++ ["" | not (null imports)]
    ++ chunkLines chunks

injectIntoExisting :: [String] -> [String] -> [String] -> [String]
injectIntoExisting body imports chunks =
  appendChunks (insertImports body additions) chunks
  where
    existing = map normalizedImport (filter isImportLine body)
    additions =
      [ line
        | requested <- imports,
          let line = importLine requested,
          normalizedImport line `notElem` existing
      ]

insertImports :: [String] -> [String] -> [String]
insertImports body [] = body
insertImports body imports =
  case lastImportLine body of
    Just index -> insertAfter index imports body
    Nothing ->
      case moduleHeaderEnd body of
        Just index -> insertAfter index imports body
        Nothing -> imports ++ [""] ++ body

lastImportLine :: [String] -> Maybe Int
lastImportLine body =
  case [index | (index, line) <- zip [0 ..] body, isImportLine line] of
    [] -> Nothing
    indices -> Just (last indices)

moduleHeaderEnd :: [String] -> Maybe Int
moduleHeaderEnd body =
  case [index | (index, line) <- zip [0 ..] body, isModuleLine line] of
    [] -> Nothing
    start : _ -> findWhere start (drop start body)

findWhere :: Int -> [String] -> Maybe Int
findWhere _ [] = Nothing
findWhere index (line : rest)
  | hasWhere line = Just index
  | otherwise = findWhere (index + 1) rest

isModuleLine :: String -> Bool
isModuleLine line = "module " `RW.prefixOf` RW.trimLine line

hasWhere :: String -> Bool
hasWhere line = "where" `elem` words (RW.trimBlock line)

insertAfter :: Int -> [String] -> [String] -> [String]
insertAfter index inserted body =
  let (before, after) = splitAt (index + 1) body
   in before ++ inserted ++ after

appendChunks :: [String] -> [String] -> [String]
appendChunks body chunks =
  dropWhileEnd blankLine body
    ++ [""]
    ++ chunkLines chunks

chunkLines :: [String] -> [String]
chunkLines chunks =
  dropWhileEnd blankLine (concatMap addGap chunks)
  where
    addGap chunk = lines chunk ++ [""]

blankLine :: String -> Bool
blankLine = null . RW.trimBlock

normalizedImport :: String -> String
normalizedImport = RW.trimBlock . RW.trimLine

importLine :: String -> String
importLine line
  | "import " `RW.prefixOf` RW.trimLine line = normalizedImport line
  | otherwise = "import " ++ RW.trimBlock line

isImportLine :: String -> Bool
isImportLine line = "import " `RW.prefixOf` RW.trimLine line
