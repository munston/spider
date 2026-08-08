module Elliot.FileEdit where

import Control.Exception
import Data.List
import Elliot.FileEdit.Diff
import Elliot.HsContract
import Robocop.FileEdit.Grep
import Elliot.FileEdit.Patch
import Robocop.FileEdit.Path
import Robocop.ModuleTransfer.Build
import System.Directory
import System.FilePath
import System.IO

elliotReadHs :: FilePath -> FilePath -> IO String
elliotReadHs repoRoot rel = do
  case guardHsRepoPath repoRoot rel of
    Left err -> pure err
    Right absPath -> do
      result <- readPathText absPath
      pure (either id (renderReadReport rel) result)

elliotReadProject :: FilePath -> FilePath -> IO String
elliotReadProject repoRoot rel = do
  case guardProjectRepoPath repoRoot rel of
    Left err -> pure err
    Right absPath -> do
      result <- readPathText absPath
      pure (either id (renderProjectReadReport rel) result)

elliotGrepHs :: FilePath -> String -> Maybe FilePath -> IO String
elliotGrepHs repoRoot pattern mRoot = do
  result <- grepHsUnder repoRoot pattern mRoot
  pure (either id id result)

elliotGrepProject :: FilePath -> String -> Maybe FilePath -> IO String
elliotGrepProject repoRoot pattern mRoot = do
  result <- grepProjectUnder repoRoot pattern mRoot
  pure (either id id result)

elliotHsDiff :: FilePath -> FilePath -> FilePath -> IO String
elliotHsDiff repoRoot rel proposedPath = do
  runWithProposed repoRoot rel proposedPath $ \relPath current proposed ->
    renderUnifiedFileDiff relPath current proposed

elliotHsPatch :: String -> FilePath -> FilePath -> FilePath -> Maybe String -> IO String
elliotHsPatch agent repoRoot rel proposedPath mTitle =
  runWithProposed repoRoot rel proposedPath $ \relPath _current proposed ->
    renderForkUpsertJson agent (patchTitle mTitle relPath) relPath proposed

elliotHsReplace :: FilePath -> FilePath -> FilePath -> FilePath -> IO String
elliotHsReplace repoRoot rel findPath replacePath = do
  result <- readReplacePreview repoRoot rel findPath replacePath
  pure (either id (\(relPath, current, proposed) -> renderUnifiedFileDiff relPath current proposed) result)

elliotHsSubmit ::
  FilePath ->
  String ->
  Bool ->
  (FilePath -> IO String) ->
  FilePath ->
  FilePath ->
  Maybe String ->
  IO String
elliotHsSubmit repoRoot agent apply submitFn rel proposedPath mTitle = do
  json <- elliotHsPatch agent repoRoot rel proposedPath mTitle
  if not ("LS_FORK_JSON_PATCH_V1" `isInfixOf` json)
    then pure json
    else
      if apply
        then submitJson submitFn json
        else pure ("hs-submit: dry-run (apply=false in config)\n" ++ json)

elliotHsReplaceSubmit ::
  FilePath ->
  String ->
  Bool ->
  (FilePath -> IO String) ->
  FilePath ->
  FilePath ->
  FilePath ->
  Maybe String ->
  IO String
elliotHsReplaceSubmit repoRoot agent apply submitFn rel findPath replacePath mTitle = do
  result <- readReplacePreview repoRoot rel findPath replacePath
  case result of
    Left err -> pure err
    Right (relPath, _current, proposed) -> do
      let json = renderForkUpsertJson agent (patchTitle mTitle relPath) relPath proposed
      if apply
        then submitJson submitFn json
        else pure ("hs-replace-submit: dry-run (apply=false in config)\n" ++ json)

runWithProposed ::
  FilePath ->
  FilePath ->
  FilePath ->
  (FilePath -> String -> String -> String) ->
  IO String
runWithProposed repoRoot rel proposedPath kont = do
  case guardHsRepoPath repoRoot rel of
    Left err -> pure err
    Right absPath -> do
      currentResult <- readPathText absPath
      proposedResult <- readPathText proposedPath
      case (currentResult, proposedResult) of
        (Left err, _) -> pure err
        (_, Left err) -> pure ("file-edit: proposed content: " ++ err)
        (Right current, Right proposed) ->
          case rejectShieldingSource rel proposed of
            Left err -> pure ("file-edit: shielding rejected\n" ++ err)
            Right () -> pure (kont rel current proposed)

readReplacePreview ::
  FilePath ->
  FilePath ->
  FilePath ->
  FilePath ->
  IO (Either String (FilePath, String, String))
readReplacePreview repoRoot rel findPath replacePath = do
  case guardHsRepoPath repoRoot rel of
    Left err -> pure (Left err)
    Right absPath -> do
      currentResult <- readPathText absPath
      findResult <- readPathText findPath
      replaceResult <- readPathText replacePath
      case (currentResult, findResult, replaceResult) of
        (Left err, _, _) -> pure (Left err)
        (_, Left err, _) -> pure (Left ("file-edit: find text: " ++ err))
        (_, _, Left err) -> pure (Left ("file-edit: replace text: " ++ err))
        (Right current, Right findText, Right replaceText) ->
          case replaceOnce current findText replaceText of
            Left err -> pure (Left err)
            Right proposed -> pure (Right (rel, current, proposed))

replaceOnce :: String -> String -> String -> Either String String
replaceOnce content findText replaceText
  | null findText = Left "hs-replace: find text empty"
  | otherwise =
      let count = occurrences findText content
       in case count of
            0 -> Left "hs-replace: find text not found"
            1 -> Right (replaceFirst content findText replaceText)
            _ -> Left ("hs-replace: find text occurs " ++ show count ++ " times; must be unique")

replaceFirst :: String -> String -> String -> String
replaceFirst haystack needle repl =
  case findSubstring needle haystack of
    Nothing -> haystack
    Just idx ->
      let (before, after) = splitAt idx haystack
       in before ++ repl ++ drop (length needle) after

occurrences :: String -> String -> Int
occurrences needle haystack = go 0 haystack
  where
    go acc s
      | null s = acc
      | needle `isPrefixOf` s = go (acc + 1) (drop (length needle) s)
      | otherwise = go acc (drop 1 s)

findSubstring :: String -> String -> Maybe Int
findSubstring needle haystack = go 0
  where
    go idx
      | idx + length needle > length haystack = Nothing
      | needle `isPrefixOf` drop idx haystack = Just idx
      | otherwise = go (idx + 1)

submitJson :: (FilePath -> IO String) -> String -> IO String
submitJson submitFn json = do
  tempDir <- getTemporaryDirectory
  (path, handle) <- openTempFile tempDir "elliot-hs-submit-"
  hPutStr handle json
  hClose handle
  attempt <- try (submitFn path) :: IO (Either SomeException String)
  removeFile path
  case attempt of
    Left err -> pure ("hs-submit failed: " ++ show err)
    Right out -> pure ("hs-submit: ok\n" ++ out)

renderReadReport :: FilePath -> String -> String
renderReadReport rel text =
  unlines
    ( [ "read-hs:",
        "  file: " ++ rel,
        "  lines: " ++ show (length (lines text)),
        "---"
      ]
        ++ zipWith (\n line -> show n ++ "|" ++ line) [1 ..] (lines text)
    )

renderProjectReadReport :: FilePath -> String -> String
renderProjectReadReport rel text =
  unlines
    ( [ "read-project:",
        "  file: " ++ rel,
        "  lines: " ++ show (length (lines text)),
        "---"
      ]
        ++ zipWith (\n line -> show n ++ "|" ++ line) [1 ..] (lines text)
    )

patchTitle :: Maybe String -> FilePath -> String
patchTitle (Just title) _ = title
patchTitle Nothing rel = "hs-edit: " ++ takeFileName rel
