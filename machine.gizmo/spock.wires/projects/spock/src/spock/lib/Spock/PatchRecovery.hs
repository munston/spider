module Spock.PatchRecovery
  ( RecoveryResult (..),
    recoverPatch,
    renderRecovery
  )
where

import Control.Exception
import Control.Monad
import Data.Maybe
import Data.List
import qualified ReadWriteAndType as RW
import System.Directory
import System.Exit
import System.FilePath
import System.IO
import System.Process

data RecoveryResult = RecoveryResult
  { recoveryPatch :: FilePath,
    recoveryConflicts :: [FilePath],
    recoveryChanged :: [FilePath]
  }
  deriving (Eq, Show)

-- | Rebase the intent of a patch made against an old commit onto a newer one.
--
-- Git's three-way cherry-pick is the authority for whether an old change still
-- advances the current head. Changes already present disappear. Paths whose
-- old intent conflicts with newer work are restored to the current version and
-- reported rather than guessed. The source repository is never modified.
recoverPatch :: FilePath -> String -> FilePath -> String -> FilePath -> IO RecoveryResult
recoverPatch repository oldBase patch current output =
  withScratch "spock-recover-" $ \work -> do
    requireFile patch
    git_ (takeDirectory work) ["clone", "-q", "--no-checkout", repository, work]
    git_ work ["checkout", "-q", "--detach", oldBase]
    git_ work ["apply", "--index", patch]
    staged <- git work ["diff", "--cached", "--name-only"]
    when (null (lines staged)) (fail "spock recover: old patch makes no change at its declared base")
    git_ work ["-c", "user.name=Spock", "-c", "user.email=spock@local", "commit", "-q", "-m", "Reconstruct old patch"]
    patched <- trim <$> git work ["rev-parse", "HEAD"]
    paths <- filter (not . null) . lines <$> git work ["diff", "--name-only", oldBase, patched]
    git_ work ["checkout", "-q", "--detach", current]
    currentCommit <- trim <$> git work ["rev-parse", "HEAD"]
    conflicts <- fmap catMaybes $ forM (zip [0 :: Int ..] paths) $ \(index, path) -> do
      body <- git work ["diff", "--binary", oldBase, patched, "--", path]
      let fragment = work </> ".git" </> ("spock-fragment-" ++ show index ++ ".patch")
      RW.writeRaw fragment body
      direct <- gitResult work ["apply", "--index", fragment]
      status <- case direct of
        ExitSuccess -> pure ExitSuccess
        _ -> gitResult work ["apply", "--3way", "--index", fragment]
      removeFile fragment
      case status of
        ExitSuccess -> pure Nothing
        _ -> do
          restoreCurrentPath work path
          integrated <- samePath work currentCommit patched path
          pure (if integrated then Nothing else Just path)
    recovered <- git work ["diff", "--cached", "--binary", currentCommit]
    changed <- sort . filter (not . null) . lines <$> git work ["diff", "--cached", "--name-only", currentCommit]
    createDirectoryIfMissing True (takeDirectory output)
    RW.writeRaw output recovered
    pure (RecoveryResult output conflicts changed)

renderRecovery :: RecoveryResult -> String
renderRecovery result =
  unlines
    [ "spock recover: ok",
      "patch: " ++ recoveryPatch result,
      "advancing-paths: " ++ renderPaths (recoveryChanged result),
      "excluded-conflicts: " ++ renderPaths (recoveryConflicts result),
      "classification: " ++ if null (recoveryChanged result) then "already-integrated-or-superseded" else "advancing-diff"
    ]

renderPaths :: [FilePath] -> String
renderPaths [] = "none"
renderPaths paths = intercalate " " paths

requireFile :: FilePath -> IO ()
requireFile path = do
  present <- doesFileExist path
  unless present (fail ("spock recover: patch file not found: " ++ path))

git :: FilePath -> [String] -> IO String
git directory arguments = do
  (status, output, problem) <- readProcessWithExitCode "git" ("-C" : directory : arguments) ""
  case status of
    ExitSuccess -> pure output
    _ -> fail ("spock recover: git " ++ unwords arguments ++ " failed: " ++ problem ++ output)

git_ :: FilePath -> [String] -> IO ()
git_ directory arguments = void (git directory arguments)

gitResult :: FilePath -> [String] -> IO ExitCode
gitResult directory arguments = do
  (status, _, _) <- readProcessWithExitCode "git" ("-C" : directory : arguments) ""
  pure status

restoreCurrentPath :: FilePath -> FilePath -> IO ()
restoreCurrentPath repository path = do
  _ <- gitResult repository ["reset", "-q", "HEAD", "--", path]
  tracked <- gitResult repository ["ls-files", "--error-unmatch", "--", path]
  case tracked of
    ExitSuccess -> git_ repository ["checkout", "-q", "HEAD", "--", path]
    _ -> do
      file <- doesFileExist (repository </> path)
      when file (removeFile (repository </> path))
      directory <- doesDirectoryExist (repository </> path)
      when directory (removePathForcibly (repository </> path))

samePath :: FilePath -> String -> String -> FilePath -> IO Bool
samePath repository left right path = do
  leftObject <- gitMaybe repository ["rev-parse", left ++ ":" ++ path]
  rightObject <- gitMaybe repository ["rev-parse", right ++ ":" ++ path]
  pure (leftObject == rightObject)

gitMaybe :: FilePath -> [String] -> IO (Maybe String)
gitMaybe directory arguments = do
  (status, output, _) <- readProcessWithExitCode "git" ("-C" : directory : arguments) ""
  pure $ case status of
    ExitSuccess -> Just (trim output)
    _ -> Nothing

withScratch :: String -> (FilePath -> IO a) -> IO a
withScratch prefix action = bracket acquire removePathForcibly action
  where
    acquire = do
      temporary <- getTemporaryDirectory
      (path, fileHandle) <- openTempFile temporary prefix
      hClose fileHandle
      removeFile path
      pure path

trim :: String -> String
trim = dropWhileEnd (`elem` ['\r', '\n', ' ', '\t']) . dropWhile (`elem` ['\r', '\n', ' ', '\t'])
