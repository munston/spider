{-|
Compatibility helpers and small adapters taken from historical Robocop
implementations. This module provides a tiny, dependency-light surface used
to exercise the snapshot `robocopy` wrapper and to hold common formatting
logic for status reporting.

Provenance: adapted fragments and ideas from
  1/robocop_snapshots/snapshots/2026/05/06/robocop/src/robocop/src/Robocop.hs
and earlier robocop versions under `1/robocop/` in the workspace.
-}

module RobocopCompat where

import qualified RobocopySnapshot as RS
import Robocop.ReadWriteAndType (FileText (..), readFileText, writeFileText)
import Data.List
import Control.Monad
import Data.Ord
import System.Directory
import System.FilePath
import Control.Exception
import Data.Char

-- | Run robocopy with the given args and return a compact string summary.
-- This is a convenience wrapper for use from `Robocop.go` routes or
-- from simple command handlers; larger integrations should call
-- `RobocopySnapshot.robocopy` directly and interpret the structured
-- result.
-- | Run the snapshot `robocopy` command and return a compact string
-- summary. This wrapper is aimed at simple command routes and tests
-- which prefer a short textual status rather than the structured
-- `RobocopyResult`.
runRobocopySimple :: FilePath -> FilePath -> [String] -> IO String
runRobocopySimple src dst args = do
  res <- RS.robocopy src dst args
  pure (formatRobocopyResult res)

-- | Render a short, human-readable summary of the robocopy result.
-- | Render a short, human-readable summary of the robocopy result.
-- The output is intentionally concise (previewing up to 100
-- characters) to make it suitable for logs and test assertions.
formatRobocopyResult :: RS.RobocopyResult -> String
formatRobocopyResult (RS.RobocopySuccess code out) =
  "robocopy:success:" ++ show code ++ "\n" ++ takePreview out
formatRobocopyResult (RS.RobocopyFailure code out err) =
  "robocopy:failure:" ++ show code ++ "\nerr:\n" ++ takePreview err

-- | Strip CRs and take a short preview of the output.
takePreview :: String -> String
takePreview s = let cleaned = filter (/= '\r') s in take 100 cleaned

-- | Duplicate a project directory, performing textual substitutions
-- of the source project name to the destination project name across
-- text files and renaming files/directories that contain the name.
-- Returns a structured 'RS.RobocopyResult' to match the snapshot API.
-- | Duplicate a project tree while performing conservative textual
-- substitutions. This function skips common build and VCS directories
-- and treats files with extensions from `textExts` as text for token
-- replacement. On success it also renames files/directories which
-- contain the original name to preserve expected basenames.
duplicateProjectWithReplace :: FilePath -> FilePath -> IO RS.RobocopyResult
duplicateProjectWithReplace src dst = do
  let excludedDirs = ["dist-newstyle","bin",".wires-verification",".stack-work","node_modules",".git"]
      textExts = [".hs",".cabal",".project",".nut",".bolt",".cog",".md",".txt",".yml",".yaml",".json",".xml",".sh",".bat",".py",".lhs",".c",".cpp",".h",".java",".js",".css",".html"]
      oldName = takeFileName (normalise src)
      newName = takeFileName (normalise dst)
      oldHyphen = map (\b -> if b == '_' then '-' else b) oldName
      newHyphen = map (\b -> if b == '_' then '-' else b) newName

  r <- try (copyTree src dst excludedDirs textExts oldName oldHyphen newName newHyphen) :: IO (Either SomeException ())
  case r of
    Left ex -> pure (RS.RobocopyFailure 1 "" (show ex))
    Right _ -> do
      -- Rename any files/dirs that contain the old name (deepest-first)
      paths <- listRecursivePaths dst
      let sorted = sortBy (comparing (negate . length)) paths
      mapM_ (renameIfMatches oldName oldHyphen newName newHyphen) sorted
      pure (RS.RobocopySuccess 0 "")

-- Recursively copy files; perform text replacements on files with known
-- text extensions. This intentionally skips excluded directories.
-- | Recursively copy directory contents from `s` to `d`. For files
-- whose extension appears in `textExts` the function will attempt to
-- read them as text and apply `multiReplace`, falling back to a
-- binary copy on read errors to avoid corrupting non-text files.
copyTree :: FilePath -> FilePath -> [FilePath] -> [String] -> String -> String -> String -> String -> IO ()
copyTree s d excluded textExts old oldHy new newHy = do
  createDirectoryIfMissing True d
  entries <- listDirectory s
  forM_ entries $ \entry -> do
    let srcPath = s </> entry
        dstPath = d </> entry
    if entry `elem` excluded
      then return ()
      else do
        isDir <- doesDirectoryExist srcPath
        if isDir
          then do
            createDirectoryIfMissing True dstPath
            copyTree srcPath dstPath excluded textExts old oldHy new newHy
          else do
            let ext = map toLower (takeExtension entry)
            if ext `elem` textExts
              then do
                -- try reading as text; fall back to binary copy on error.
                -- The rewritten copy is written back in the source's own newline
                -- form, so duplicating a CRLF file no longer silently produces
                -- an LF one.
                eres <- try (readFileText srcPath) :: IO (Either SomeException FileText)
                case eres of
                  Left _ -> copyFile srcPath dstPath
                  Right ft -> do
                    let replaced = multiReplace (fileTextBody ft) old oldHy new newHy
                    writeFileText ft {fileTextPath = dstPath, fileTextBody = replaced}
              else copyFile srcPath dstPath

-- Replace multiple variants in a String value
-- | Replace multiple variants of the project name inside the given
-- text. We handle underscore and hyphen forms as well as a base-name
-- variant to cover messages like "hello world!" ÔåÆ "hello alice!".
multiReplace :: String -> String -> String -> String -> String -> String
multiReplace txt old oldHy new newHy =
  let oldBase = last (splitOnChar '_' old)
      newBase = last (splitOnChar '_' new)
      oldBaseHy = map (\c -> if c == '_' then '-' else c) oldBase
      newBaseHy = map (\c -> if c == '_' then '-' else c) newBase
      pairs = [(old, new), (oldHy, newHy), (oldBase, newBase), (oldBaseHy, newBaseHy)]
  in replaceStr txt pairs

-- | Utility: split a string on a single character, preserving empty
-- elements (useful for parsing tokens like "hello_alice").
splitOnChar :: Char -> String -> [String]
splitOnChar _ "" = [""]
splitOnChar c s = case break (== c) s of
  (l, []) -> [l]
  (l, _ : r) -> l : splitOnChar c r

-- List all files and directories (including directories) under a root
-- | Recursively list all files and directories under a root. Returns
-- an empty list if the root does not exist.
listRecursivePaths :: FilePath -> IO [FilePath]
listRecursivePaths root = do
  exists <- doesDirectoryExist root
  if not exists
    then return []
    else do
      entries <- listDirectory root
      paths <- forM entries $ \e -> do
        let full = root </> e
        isDir <- doesDirectoryExist full
        if isDir
          then do
            rest <- listRecursivePaths full
            return (full : rest)
          else return [full]
      return (concat paths)

-- Rename path if its basename contains the old name or its hyphen form
-- | Rename a file or directory whose basename contains the old token
-- (or its hyphen variant). The function is safe against overwriting
-- existing targets and will silently skip when a target exists.
renameIfMatches :: String -> String -> String -> String -> FilePath -> IO ()
renameIfMatches old oldHy new newHy path = do
  let base = takeFileName path
  if old `isInfixOf` base || oldHy `isInfixOf` base
    then do
      let newBase = replaceStr base [(old, new), (oldHy, newHy)]
          target = takeDirectory path </> newBase
      isDir <- doesDirectoryExist path
      exists <- doesPathExist target
      if exists
        then return ()
        else if isDir
          then renameDirectory path target
          else renameFile path target
    else return ()

-- | Replace a list of (from,to) pairs in a string in order.
replaceStr :: String -> [(String,String)] -> String
replaceStr s pairs = foldl (\acc (a,b) -> replaceAll acc a b) s pairs

-- | Replace all non-overlapping occurrences of `a` with `b`.
replaceAll :: String -> String -> String -> String
replaceAll str a b
  | a == "" = str
  | otherwise = go str
  where
    go s' = case breakOn a s' of
      Nothing -> s'
      Just (pre,post) -> pre ++ b ++ go (drop (length a) post)

-- | Lightweight first-occurrence breaker: returns (prefix,remainder)
-- where remainder begins at the matched pattern.
breakOn :: String -> String -> Maybe (String,String)
breakOn pat s = search "" s
  where
    lp = length pat
    search acc rest
      | pat `isPrefixOf` rest = Just (reverse acc, rest)
      | null rest = Nothing
      | otherwise = search (head rest:acc) (tail rest)

-- | Remove a file or directory (recursively) if it exists. Non-fatal on errors.
removeIfExists :: FilePath -> IO ()
removeIfExists path = do
  exists <- doesPathExist path
  if not exists
    then return ()
    else do
      _ <- try (removePathForcibly path) :: IO (Either SomeException ())
      return ()

