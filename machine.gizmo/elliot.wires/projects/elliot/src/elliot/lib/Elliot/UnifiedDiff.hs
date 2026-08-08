module Elliot.UnifiedDiff where

import Control.Exception
import Data.List
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as Bytes
import qualified Data.Text as Text
import Elliot.FileEdit.Patch
import Elliot.HsContract
import Robocop.FileEdit.Path
import Robocop.ModuleTransfer.Build
import System.Directory
import System.FilePath
import System.IO

data Hunk = Hunk Int [String]

-- Elliot owns this effect morphism: validate a model diff against the current
-- guarded file, make the Forks patch, and submit it through the supplied gate.
elliotJsonDiffSubmit :: FilePath -> String -> Bool -> (FilePath -> IO String) -> FilePath -> Maybe String -> IO String
elliotJsonDiffSubmit repoRoot agent apply submitFn diffPath mTitle = do
  diffResult <- readPathText diffPath
  case diffResult of
    Left err -> pure ("hs-json-diff-submit: diff: " ++ err)
    Right diffText ->
      case parseJsonDiff diffText of
        Left err -> pure ("hs-json-diff-submit: " ++ err)
        Right (target, hunks) ->
          case guardRepairRepoPath repoRoot target of
            Left err -> pure ("hs-json-diff-submit: " ++ err)
            Right absoluteTarget -> do
              currentResult <- readPathText absoluteTarget
              case currentResult of
                Left err -> pure ("hs-json-diff-submit: current file: " ++ err)
                Right current ->
                  case applyHunks current hunks of
                    Left err -> pure ("hs-json-diff-submit: " ++ err)
                    Right proposed ->
                      case validateRepairContent target proposed of
                        Left err -> pure ("hs-json-diff-submit: shielding rejected\n" ++ err)
                        Right () -> do
                          let json = renderForkUpsertJson agent (patchTitle mTitle target) target proposed
                          if apply
                            then submitJson submitFn json
                            else pure ("hs-json-diff-submit: dry-run (apply=false in config)\n" ++ json)

parseJsonDiff :: String -> Either String (FilePath, [Hunk])
parseJsonDiff text =
  case Aeson.eitherDecode (Bytes.pack text) of
    Left err -> Left ("invalid JSON diff: " ++ err)
    Right (Aeson.Object object) -> do
      format <- jsonString object "format"
      action <- jsonString object "action"
      if action /= "PATCH"
            then Left ("proposal action is " ++ action ++ "; no patch was landed")
            else do
              target <- jsonString object "path"
              diff <- jsonString object "diff"
              (headerTarget, hunks) <- parseUnified diff
              if normalisePath target /= normalisePath headerTarget
                then Left "JSON path and unified-diff path differ"
                else validateRepairFormat format target >> Right (target, hunks)
    Right _ -> Left "JSON diff must be an object"

jsonString :: Aeson.Object -> String -> Either String String
jsonString object name =
  case KeyMap.lookup (Key.fromString name) object of
    Just (Aeson.String value) -> Right (Text.unpack value)
    _ -> Left ("JSON diff missing string field: " ++ name)

parseUnified :: String -> Either String (FilePath, [Hunk])
parseUnified diffText =
  case dropWhile (not . isOldHeader) (lines diffText) of
    oldHeader : newHeader : rest -> do
      target <- parseTarget oldHeader newHeader
      hunks <- parseHunks rest
      if null hunks then Left "unified diff contains no hunks" else Right (target, hunks)
    _ -> Left "expected --- a/<repair-file> followed by +++ b/<repair-file>"

parseTarget :: String -> String -> Either String FilePath
parseTarget oldHeader newHeader =
  case (stripPrefix "--- a/" oldHeader, stripPrefix "+++ b/" newHeader) of
    (Just oldPath, Just newPath)
      | oldPath == newPath && takeExtension oldPath `elem` (".hs" : projectExtensions) -> Right oldPath
      | oldPath /= newPath -> Left "old and new diff paths differ"
      | otherwise -> Left "unified diff target is not Haskell source or a project descriptor"
    _ -> Left "expected --- a/<repair-file> followed by +++ b/<repair-file>"

validateRepairFormat :: String -> FilePath -> Either String ()
validateRepairFormat format target
  | takeExtension target == ".hs" && format == "LS_HS_UNIFIED_DIFF_V1" = Right ()
  | takeExtension target `elem` projectExtensions && format == "LS_HASKELL_PROJECT_UNIFIED_DIFF_V1" = Right ()
  | otherwise = Left "JSON diff format does not match target kind"

validateRepairContent :: FilePath -> String -> Either String ()
validateRepairContent target proposed
  | takeExtension target == ".hs" = rejectShieldingSource target proposed
  | otherwise = Right ()

parseHunks :: [String] -> Either String [Hunk]
parseHunks remaining =
  case dropWhile null remaining of
    [] -> Right []
    header : rest
      | "@@ " `isPrefixOf` header -> do
          start <- parseOldStart header
          let (operations, after) = span (not . isHunkHeader) rest
          validateOperations operations
          more <- parseHunks after
          Right (Hunk start operations : more)
      | otherwise -> Left "unexpected text outside a unified-diff hunk"

parseOldStart :: String -> Either String Int
parseOldStart header =
  case words header of
    _ : oldRange : _ ->
      let digits = takeWhile (`elem` ['0' .. '9']) (drop 1 oldRange)
       in case reads digits of
            [(start, "")] | start > 0 -> Right start
            _ -> Left "invalid unified-diff old range"
    _ -> Left "invalid unified-diff hunk header"

validateOperations :: [String] -> Either String ()
validateOperations [] = Right ()
validateOperations (line : rest)
  | null line = Left "empty unified-diff operation"
  | head line `elem` [' ', '+', '-', '\\'] = validateOperations rest
  | otherwise = Left "unified-diff operation lacks a prefix"

isOldHeader :: String -> Bool
isOldHeader = isPrefixOf "--- a/"

isHunkHeader :: String -> Bool
isHunkHeader = isPrefixOf "@@ "

applyHunks :: String -> [Hunk] -> Either String String
applyHunks current hunks = go 0 (lines current) [] hunks
  where
    go _ remaining emitted [] = Right (unlines (emitted ++ remaining))
    go consumed remaining emitted (Hunk start operations : rest) = do
      let beforeCount = start - 1 - consumed
      if beforeCount < 0
        then Left "unified-diff hunks overlap or are out of order"
        else do
          let (before, atHunk) = splitAt beforeCount remaining
          if length before /= beforeCount
            then Left "unified-diff hunk starts past end of current file"
            else do
              (replacement, afterHunk, used) <- applyOperations atHunk operations [] 0
              go (consumed + beforeCount + used) afterHunk (emitted ++ before ++ replacement) rest

applyOperations :: [String] -> [String] -> [String] -> Int -> Either String ([String], [String], Int)
applyOperations remaining [] emitted used = Right (emitted, remaining, used)
applyOperations remaining (operation : rest) emitted used
  | "\\ No newline at end of file" `isPrefixOf` operation = applyOperations remaining rest emitted used
  | null operation = Left "empty unified-diff operation"
  | otherwise =
      case head operation of
        '+' -> applyOperations remaining rest (emitted ++ [tail operation]) used
        ' ' -> consumeMatching remaining rest emitted used (tail operation) True
        '-' -> consumeMatching remaining rest emitted used (tail operation) False
        _ -> Left "unsupported unified-diff operation"

consumeMatching :: [String] -> [String] -> [String] -> Int -> String -> Bool -> Either String ([String], [String], Int)
consumeMatching remaining rest emitted used expected keep =
  case remaining of
    actual : after
      | actual == expected ->
          applyOperations after rest (if keep then emitted ++ [actual] else emitted) (used + 1)
      | otherwise -> Left "unified-diff context does not match current file"
    [] -> Left "unified-diff consumes past end of current file"

submitJson :: (FilePath -> IO String) -> String -> IO String
submitJson submitFn json =
  case (Aeson.eitherDecode (Bytes.pack json) :: Either String Aeson.Value) of
    Left err -> pure ("hs-json-diff-submit: generated invalid Forks JSON: " ++ err)
    Right value -> do
      tempDir <- getTemporaryDirectory
      (jsonPath, handle) <- openTempFile tempDir "elliot-unified-diff-"
      hSetBinaryMode handle True
      Bytes.hPutStr handle (Aeson.encode value)
      hClose handle
      attempt <- try (submitFn jsonPath) :: IO (Either SomeException String)
      removeFile jsonPath
      case attempt of
        Left err -> pure ("hs-json-diff-submit failed: " ++ show err)
        Right out -> pure ("hs-json-diff-submit: ok\n" ++ out)

patchTitle :: Maybe String -> FilePath -> String
patchTitle (Just title) _ = title
patchTitle Nothing target = "unified diff: " ++ takeFileName target

-- When an agent edited sources outside Elliot, reconcile by deriving a governed
-- unified diff from a proposed full file and landing it through forks.
elliotReconcileSubmit ::
  FilePath ->
  String ->
  Bool ->
  (FilePath -> IO String) ->
  FilePath ->
  FilePath ->
  Maybe String ->
  IO String
elliotReconcileSubmit repoRoot agent apply submitFn rel proposedPath mTitle = do
  case guardHsRepoPath repoRoot rel of
    Left err -> pure ("hs-reconcile-submit: " ++ err)
    Right absoluteTarget -> do
      currentResult <- readPathText absoluteTarget
      proposedResult <- readPathText proposedPath
      case (currentResult, proposedResult) of
        (Left err, _) -> pure ("hs-reconcile-submit: current file: " ++ err)
        (_, Left err) -> pure ("hs-reconcile-submit: proposed file: " ++ err)
        (Right current, Right proposed) ->
          if current == proposed
            then
              pure
                ( unlines
                    [ "hs-reconcile-submit: no changes",
                      "file: " ++ rel,
                      "note: proposed content matches current file"
                    ]
                )
            else
              case rejectShieldingSource rel proposed of
                Left err -> pure ("hs-reconcile-submit: shielding rejected\n" ++ err)
                Right () -> do
                  let json = renderForkUpsertJson agent (patchTitle mTitle rel) rel proposed
                  if apply
                    then submitJson submitFn json
                    else pure ("hs-reconcile-submit: dry-run (apply=false in config)\n" ++ json)

normalisePath :: FilePath -> FilePath
normalisePath = map (\c -> if c == '\\' then '/' else c)
