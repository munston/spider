{-# LANGUAGE ScopedTypeVariables #-}

-- | The shared foundation the governed repository operations are built from.
--
-- These are the pieces every operation needs before it can do anything specific:
-- how to run git and read its output without corrupting it, how to name a
-- branch, how to take a disposable worktree, and how to read a flag off a
-- command line. They were defined alongside the operations that use them, which
-- left no layer beneath those operations for a composite to sit on: anything
-- wanting to sequence several of them had to be defined in the same module,
-- and a module holding a composite could not be imported back without a cycle.
--
-- Holding them here gives the operations a base to import, and gives a
-- composite somewhere to stand that is beneath the operations rather than
-- beside them.
module OperationsHost.Base where

import Control.Exception
import Data.Char
import Data.List
import System.Directory
import System.Exit
import System.FilePath
import System.IO
import System.Process

-- | Where the agent roster is recorded.
--
-- The roster is governed rather than compiled in, so adding a colleague is a
-- landing rather than a rebuild, and every machine working the same origin
-- agrees on who exists. Landing amalgamates every lane on the roster, so a name
-- here costs a branch and an acceptance record on every gadget: add one when
-- someone starts using it, remove it when they stop.
rosterRelPath :: FilePath
rosterRelPath = "forks/agents"

-- | The roster used when none has been recorded yet.
defaultAgents :: [String]
defaultAgents = ["ed", "edd"]

-- | Read the roster from a collection.
--
-- One name per line, blanks and # comments ignored. A missing file means a
-- collection that predates the roster, which falls back to the default rather
-- than behaving as though nobody exists.
readRoster :: FilePath -> IO [String]
readRoster root = do
  let path = root </> rosterRelPath
  present <- doesFileExist path
  if not present
    then pure defaultAgents
    else do
      text <- readFile path
      length text `seq` pure ()
      let names = [trim line | line <- lines text, not (null (trim line)), not ("#" `isPrefixOf` trim line)]
      pure (if null names then defaultAgents else nub names)

writeRoster :: FilePath -> [String] -> IO ()
writeRoster root names = do
  let path = root </> rosterRelPath
  createDirectoryIfMissing True (takeDirectory path)
  writeFile
    path
    ( unlines
        ( "# Agent lanes this collection runs. One name per line."
            : "# Landing amalgamates every lane listed here."
            : nub names
        )
    )

mainRef :: String
mainRef = "origin/main"

forksDir :: FilePath
forksDir = ".forks"

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- CLI parsing

flag :: String -> [String] -> Bool
flag f = elem f

option :: String -> [String] -> Maybe String
option _ [] = Nothing
option k (x : y : xs)
  | x == k = Just y
  | otherwise = option k (y : xs)
option _ [_] = Nothing

positionals :: [String] -> [String]
positionals [] = []
positionals (x : xs)
  | "--" `isPrefixOf` x = case xs of
      [] -> []
      (_ : rest) -> positionals rest
  | otherwise = x : positionals xs

-- | Agents named on the command line, or the whole roster when none are.
parseAgents :: [String] -> [String] -> [String]
parseAgents roster argv = case valuesAfter "--agents" argv of
  [] -> roster
  xs -> xs

valuesAfter :: String -> [String] -> [String]
valuesAfter _ [] = []
valuesAfter k (x : xs)
  | x == k = takeWhile (not . isPrefixOf "--") xs
  | otherwise = valuesAfter k xs

-- Git helpers

-- | The encoding git output must be read with, and patches written back with.
--
-- readCreateProcessWithExitCode decodes a child's stdout using the process
-- locale, which on Windows is a legacy code page rather than UTF-8. Every
-- non-ASCII byte in a captured patch was therefore rewritten before the patch
-- was ever applied: one arrow in one comment is enough to make a captured diff
-- stop matching the file it was taken from, and amalgamation then reports the
-- submission as needing manual reconciliation for a change nobody made. The
-- ROUNDTRIP variant also survives bytes that are not valid UTF-8, restoring
-- them exactly when written back, so a patch passes through unchanged whatever
-- it happens to contain.
utf8Roundtrip :: IO TextEncoding
utf8Roundtrip = mkTextEncoding "UTF-8//ROUNDTRIP"

-- | Run git, capturing stdout and stderr without re-encoding them.
gitCapture :: FilePath -> [String] -> IO (ExitCode, String, String)
gitCapture root args = do
  enc <- utf8Roundtrip
  let cp =
        (proc "git" args)
          { cwd = Just root,
            std_out = CreatePipe,
            std_err = CreatePipe
          }
  (_, mOut, mErr, ph) <- createProcess cp
  case (mOut, mErr) of
    (Just hout, Just herr) -> do
      mapM_ (\h -> hSetEncoding h enc >> hSetNewlineMode h noNewlineTranslation) [hout, herr]
      out <- hGetContents hout
      err <- hGetContents herr
      length out `seq` length err `seq` pure ()
      code <- waitForProcess ph
      pure (code, out, err)
    _ -> do
      code <- waitForProcess ph
      pure (code, "", "")

git :: FilePath -> [String] -> IO String
git root args = do
  (code, out, err) <- gitCapture root args
  case code of
    ExitSuccess -> pure (trim out)
    ExitFailure _ -> fail ("git " ++ unwords args ++ " failed in " ++ root ++ "\n" ++ out ++ err)

git_ :: FilePath -> [String] -> IO ()
git_ root args = git root args >> pure ()

gitRaw :: FilePath -> [String] -> IO String
gitRaw root args = do
  (code, out, err) <- gitCapture root args
  case code of
    ExitSuccess -> pure out
    ExitFailure _ -> fail ("git " ++ unwords args ++ " failed in " ++ root ++ "\n" ++ out ++ err)

gitMaybe :: FilePath -> [String] -> IO (Maybe String)
gitMaybe root args = do
  (code, out, _) <- readCreateProcessWithExitCode ((proc "git" args) {cwd = Just root}) ""
  pure $ case code of
    ExitSuccess -> Just (trim out)
    ExitFailure _ -> Nothing

gitRawMaybe :: FilePath -> [String] -> IO (Maybe String)
gitRawMaybe root args = do
  (code, out, _) <- gitCapture root args
  pure $ case code of
    ExitSuccess -> Just out
    ExitFailure _ -> Nothing

gitInput :: FilePath -> [String] -> String -> IO ()
gitInput root args input = do
  let cp = (proc "git" args) {cwd = Just root, std_in = CreatePipe}
  (code, out, err) <- readCreateProcessWithExitCode cp input
  case code of
    ExitSuccess -> pure ()
    ExitFailure _ -> fail ("git " ++ unwords args ++ " failed in " ++ root ++ "\n" ++ out ++ err)

refExists :: FilePath -> String -> IO Bool
refExists root ref = do
  r <- gitMaybe root ["rev-parse", "--verify", ref]
  pure (maybe False (const True) r)

commitOf :: FilePath -> String -> IO String
commitOf root ref = git root ["rev-parse", ref]

treeOf :: FilePath -> String -> IO String
treeOf root ref = git root ["rev-parse", ref ++ "^{tree}"]

bestRef :: FilePath -> String -> IO String
bestRef root ref
  | "origin/" `isPrefixOf` ref = pure ref
  | otherwise = do
      let remote = "origin/" ++ ref
      e <- refExists root remote
      pure (if e then remote else ref)

refDescendsFrom :: FilePath -> String -> String -> IO Bool
refDescendsFrom root ancestor ref = do
  (code, _, _) <-
    readCreateProcessWithExitCode
      ((proc "git" ["merge-base", "--is-ancestor", ancestor, ref]) {cwd = Just root})
      ""
  pure (code == ExitSuccess)

forceAlign :: FilePath -> String -> String -> IO ()
forceAlign root branch source = do
  src <- bestRef root source
  oid <- commitOf root src
  local <- refExists root branch
  if local then git_ root ["branch", "-f", branch, oid] else git_ root ["branch", branch, oid]
  git_ root ["push", "-q", "--force-with-lease", "origin", oid ++ ":refs/heads/" ++ branch]
  git_ root ["fetch", "-q", "--prune", "origin"]

safeRemoveDir :: FilePath -> IO ()
safeRemoveDir p = removeDirectoryRecursive p `catch` \(_ :: SomeException) -> pure ()

worktree :: FilePath -> FilePath -> String -> IO FilePath
worktree root token ref = do
  let p = root </> forksDir </> token
  safeRemoveDir p
  createDirectoryIfMissing True (takeDirectory p)
  git_ root ["worktree", "add", "-q", "--detach", p, ref]
  pure p

removeWorktree :: FilePath -> FilePath -> IO ()
removeWorktree root p = git_ root ["worktree", "remove", "--force", p] `catch` \(_ :: SomeException) -> safeRemoveDir p

runShell :: FilePath -> String -> IO ()
runShell root command = do
  (code, out, err) <- readCreateProcessWithExitCode ((shell command) {cwd = Just root}) ""
  case code of
    ExitSuccess -> pure ()
    ExitFailure _ -> fail ("verification failed: " ++ command ++ "\n" ++ out ++ err)

-- Branch names

integrationBranch :: String -> String -> String
integrationBranch gizmo gadget = "gadgets/" ++ cleanName gizmo ++ "/" ++ cleanName gadget ++ "/main"

targetRef :: String -> String -> String
targetRef gizmo gadget = "origin/" ++ integrationBranch gizmo gadget

gadgetAgentBranch :: String -> String -> String -> String
gadgetAgentBranch gizmo gadget agent = "gadget-agents/" ++ cleanName gizmo ++ "/" ++ cleanName gadget ++ "/" ++ cleanName agent

repoAgentBranch :: String -> String
repoAgentBranch a = "agents/" ++ cleanName a

cleanName :: String -> String
cleanName s
  | not (null s) && all (\c -> isAlphaNum c || c `elem` ("._-" :: String)) s = s
  | otherwise = error ("invalid name: " ++ show s)
