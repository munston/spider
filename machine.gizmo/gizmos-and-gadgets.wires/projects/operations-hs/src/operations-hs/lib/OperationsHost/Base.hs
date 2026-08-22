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

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Char
import Data.IORef
import Data.List
import Data.Time.Clock
import System.Directory
import System.Exit
import System.FilePath
import System.IO
import System.IO.Unsafe
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
import qualified ReadWriteAndType as RW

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
      text <- RW.readFileStrict path
      length text `seq` pure ()
      let names = [trim line | line <- lines text, not (null (trim line)), not ("#" `isPrefixOf` trim line)]
      pure (if null names then defaultAgents else nub names)

writeRoster :: FilePath -> [String] -> IO ()
writeRoster root names = do
  let path = root </> rosterRelPath
  createDirectoryIfMissing True (takeDirectory path)
  RW.writeFileTextAs path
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

-- | Run git, capturing stdout and stderr under CommandProcessor text policy.
-- | Every git call the operations layer makes, with the slow ones narrated.
--
-- Landing runs dozens of git operations and captures the output of all of them,
-- so a fetch or a worktree add against a large repository showed nothing at all
-- while it ran. From outside, a landing that was working and a landing that was
-- wedged looked identical: one line saying micron had started, then silence for
-- minutes.
--
-- Announcing every call would bury the console, because most return in
-- milliseconds. So a call says nothing unless it is still running after a
-- second, and then it names itself and reports how long it took. Quiet means
-- fast, and anything you see is something that was actually worth waiting for.
gitCapture :: FilePath -> [String] -> IO (ExitCode, String, String)
gitCapture root args = do
  slow <- newIORef False
  herald <-
    forkIO
      ( do
          threadDelay 1000000
          writeIORef slow True
          RW.putStrLn ("  ops: " ++ prettyGit args ++ " ...")
      )
  started <- getCurrentTime
  outcome <- Cmd.captureIn (Just root) "git" args `finally` killThread herald
  -- A push changes what origin holds, so the next reader must not be served
  -- from the fetch window. Invalidating here rather than at each call site
  -- covers pushes made from promotion worktrees too, which do not share this
  -- root and could otherwise leave the cache claiming freshness it lost.
  when ("push" `elem` args) invalidateOriginFetch
  announced <- readIORef slow
  when announced $ do
    ended <- getCurrentTime
    RW.putStrLn
      ("  ops: " ++ prettyGit args ++ " done in " ++ show (round (diffUTCTime ended started) :: Int) ++ "s")
  pure outcome

-- | A git invocation short enough to read in a console.
--
-- Refs and paths are the long part and the least informative: the verb and its
-- subject say what is happening, and a full ref spec wraps the line. Long
-- arguments keep their tail, because that is where a branch or gadget name is.
prettyGit :: [String] -> String
prettyGit args = "git " ++ unwords (map shorten (take 4 (filter informative args)))
  where
    informative argument = not ("-q" == argument || "--quiet" == argument)
    shorten argument
      | length argument <= 34 = argument
      | otherwise = "..." ++ drop (length argument - 31) argument

-- | When origin was last fetched in this run.
{-# NOINLINE lastOriginFetch #-}
lastOriginFetch :: IORef (Maybe UTCTime)
lastOriginFetch = unsafePerformIO (newIORef Nothing)

-- | Fetch origin, but not again if it was just fetched.
--
-- A landing calls this from dozens of places -- before a guard, before a
-- promotion, after a push, inside a loop over integration refs -- because each
-- step wants to be sure it is reasoning about current refs. Individually that
-- is right; collectively it fetched the same repository forty-odd times in one
-- run, and against three hundred megabytes that is most of a minute spent
-- confirming nothing had changed.
--
-- A few seconds of staleness is safe here because within one landing this
-- process is the only writer, and its own pushes update the remote-tracking
-- refs directly. The window is short enough that a genuinely concurrent change
-- is still picked up by the next phase.
fetchOrigin :: FilePath -> IO ()
fetchOrigin root = do
  now <- getCurrentTime
  previous <- readIORef lastOriginFetch
  let recent = maybe False (\stamp -> diffUTCTime now stamp < 10) previous
  unless recent $ do
    git_ root ["fetch", "-q", "--prune", "origin"]
    writeIORef lastOriginFetch (Just now)

-- | Force the next 'fetchOrigin' to go to the remote.
invalidateOriginFetch :: IO ()
invalidateOriginFetch = writeIORef lastOriginFetch Nothing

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
  (code, out, _) <- Cmd.captureIn (Just root) "git" args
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
  let cp = Cmd.pipeStdin (Cmd.inDirectory root (Cmd.proc "git" args))
  (code, out, err) <- Cmd.readCreateProcessWithExitCode cp input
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
    Cmd.captureIn (Just root) "git" ["merge-base", "--is-ancestor", ancestor, ref]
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

-- | A disposable worktree at a known path.
--
-- The directory is cleared first, and then the registration is too. Removing
-- only the directory leaves git holding an administrative entry for it, and the
-- next add refuses with "missing but already registered" -- so one interrupted
-- run poisoned that path for every run after it, and the recovery was a manual
-- prune. Any failure between add and remove leaves exactly that state, which
-- makes it the normal case rather than an unlucky one.
worktree :: FilePath -> FilePath -> String -> IO FilePath
worktree root token ref = do
  let p = root </> forksDir </> token
  safeRemoveDir p
  git_ root ["worktree", "prune"]
  createDirectoryIfMissing True (takeDirectory p)
  git_ root ["worktree", "add", "-q", "--detach", p, ref]
  pure p

-- | A worktree holding only the directories named, and nothing else.
--
-- A full checkout of this collection is sixty megabytes across seventeen
-- hundred files, and most of it is content a governance operation never reads:
-- the shipped installer payload, the site's images. Materialising all of it to
-- write one regenerated file cost several seconds per worktree, on an operation
-- that runs on most installer passes.
--
-- Sparse checkout keeps that cost proportional to what is actually being
-- written. Paths outside the cone are marked skip-worktree rather than missing,
-- so `git add -A` still sees a complete tree and will not stage their deletion
-- -- which is what makes this safe to commit from.
--
-- Falls back to a full checkout if sparse setup fails, because a slow landing
-- is better than a wrong one.
sparseWorktree :: FilePath -> FilePath -> String -> [FilePath] -> IO FilePath
sparseWorktree root token ref directories = do
  let p = root </> forksDir </> token
  safeRemoveDir p
  git_ root ["worktree", "prune"]
  createDirectoryIfMissing True (takeDirectory p)
  git_ root ["worktree", "add", "-q", "--no-checkout", "--detach", p, ref]
  outcome <-
    try
      ( do
          git_ p ["sparse-checkout", "init", "--cone"]
          git_ p (["sparse-checkout", "set"] ++ nub directories)
          git_ p ["checkout", "-q"]
      ) ::
      IO (Either SomeException ())
  case outcome of
    Right () -> pure p
    Left _ -> do
      git_ p ["sparse-checkout", "disable"] `catch` \(_ :: SomeException) -> pure ()
      git_ p ["checkout", "-q"]
      pure p

removeWorktree :: FilePath -> FilePath -> IO ()
removeWorktree root p = git_ root ["worktree", "remove", "--force", p] `catch` \(_ :: SomeException) -> safeRemoveDir p

-- | Run a verification command, reporting its output as it happens.
--
-- This is the longest step of a landing and it used to be the silent one: the
-- output was captured and then thrown away on success, so a compile that was
-- working looked identical to a compile that was stuck. Echoing it means the
-- caller -- and the connector reading the caller's stdout -- can see which
-- module is being built, and see it stop.
runShell :: FilePath -> String -> IO ()
runShell root command = do
  (code, out, err) <-
    Cmd.captureShellInEchoing (Just root) command (\line -> RW.putStrLn ("  | " ++ line))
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
