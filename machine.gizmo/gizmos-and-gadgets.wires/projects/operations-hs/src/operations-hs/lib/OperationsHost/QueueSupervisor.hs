{-# LANGUAGE ScopedTypeVariables #-}

-- | Durable intent and mutual exclusion for automatic scratchpad submission.
--
-- A replay snapshot describes bytes.  It does not say that the owner has
-- authorised those bytes to land.  A supervisor job is that missing durable
-- intent.  Jobs survive a failed process and are removed only after promotion.
-- The target lock serialises every submission for one gadget so that two
-- agents cannot both validate the same main commit and race through
-- amalgamation.
module OperationsHost.QueueSupervisor where

import Control.Exception
import Control.Monad
import Data.Char
import Data.List
import Data.Time.Clock
import qualified ReadWriteAndType as RW
import System.Directory
import System.FilePath
import System.IO.Error

data Job = Job
  { jobGizmo :: String,
    jobGadget :: String,
    jobAgent :: String,
    jobBase :: String,
    jobTarget :: String,
    jobDepth :: Int,
    jobLastFailure :: Maybe String
  }
  deriving (Eq, Show)

supervisorRoot :: FilePath -> FilePath
supervisorRoot root = root </> ".forks" </> "queue-supervisor"

jobPath :: FilePath -> String -> String -> String -> FilePath
jobPath root gizmo gadget agent =
  supervisorRoot root </> "jobs" </> token (gizmo ++ "_" ++ gadget ++ "_" ++ agent) <.> "job"

lockPath :: FilePath -> String -> String -> FilePath
lockPath root gizmo gadget =
  supervisorRoot root </> "locks" </> token (gizmo ++ "_" ++ gadget) <.> "lock"

writeJob :: FilePath -> Job -> IO ()
writeJob root job = do
  let path = jobPath root (jobGizmo job) (jobGadget job) (jobAgent job)
  createDirectoryIfMissing True (takeDirectory path)
  RW.writeFileTextAs path (renderJob job)

recordFailure :: FilePath -> Job -> String -> IO ()
recordFailure root job problem =
  writeJob root job {jobLastFailure = Just (singleLine problem)}

removeJob :: FilePath -> Job -> IO ()
removeJob root job = do
  let path = jobPath root (jobGizmo job) (jobGadget job) (jobAgent job)
  present <- doesFileExist path
  when present (removeFile path)

pendingJobs :: FilePath -> String -> String -> IO [Job]
pendingJobs root gizmo gadget = do
  jobs <- allPendingJobs root
  pure [job | job <- jobs, jobGizmo job == gizmo, jobGadget job == gadget]

allPendingJobs :: FilePath -> IO [Job]
allPendingJobs root = do
  let directory = supervisorRoot root </> "jobs"
  present <- doesDirectoryExist directory
  if not present
    then pure []
    else do
      names <- sort <$> listDirectory directory
      parsed <- forM [name | name <- names, takeExtension name == ".job"] $ \name -> do
        let path = directory </> name
        isFile <- doesFileExist path
        if not isFile
          then pure Nothing
          else do
            body <- RW.readFileStrict path
            case parseJob body of
              Left problem -> fail ("queue-supervisor: invalid durable job " ++ path ++ ": " ++ problem)
              Right job -> pure (Just job)
      pure [job | Just job <- parsed]

-- | How long a lock may sit untouched before it is treated as abandoned.
--
-- Generous, because the cost of the two mistakes is not symmetric. Reclaiming a
-- lock that is still live would let two landings write the same refs at once;
-- waiting too long only delays a person who can read the message and clear it.
-- A cold verification build is the longest legitimate hold and is far inside
-- this.
abandonedLockAge :: NominalDiffTime
abandonedLockAge = 60 * 60

-- | Take the lock for a target, reclaiming one whose holder is gone.
--
-- The lock is a directory, which makes acquiring it atomic, and it is released
-- by 'finally' when the landing ends however it ends. What 'finally' cannot
-- cover is the process not ending -- an interrupt, a closed console, a machine
-- restart -- and then the directory outlives its owner. Nothing recorded who
-- held it or when, so every later landing failed with "submission already
-- active" and no way to tell a live holder from a dead one; the only recovery
-- was deleting the directory by hand, which is also the one action that can
-- corrupt a landing that really is running.
--
-- So the lock now says when it was taken. A collision younger than
-- 'abandonedLockAge' is reported as a genuine conflict and left alone. An older
-- one is announced and reclaimed, because no landing runs for an hour.
tryWithTargetLock :: FilePath -> String -> String -> IO a -> IO (Maybe a)
tryWithTargetLock root gizmo gadget action = do
  let path = lockPath root gizmo gadget
  createDirectoryIfMissing True (takeDirectory path)
  acquired <- try (createDirectory path)
  case acquired of
    Left problem
      | isAlreadyExistsError problem -> do
          stale <- lockIsAbandoned path
          if not stale
            then pure Nothing
            else do
              RW.putStrLn ("queue-supervisor: reclaiming abandoned lock for " ++ gizmo ++ "/" ++ gadget)
              removed <- try (removeDirectoryRecursive path) :: IO (Either IOException ())
              case removed of
                Left _ -> pure Nothing
                Right () -> tryWithTargetLock root gizmo gadget action
      | otherwise -> throwIO (problem :: IOException)
    Right () -> do
      markLockHeld path
      Just <$> action `finally` removeDirectoryRecursive path

-- | Record when this lock was taken, for a later run to judge.
markLockHeld :: FilePath -> IO ()
markLockHeld path = do
  now <- getCurrentTime
  outcome <- try (RW.writeFileTextAs (path </> "held-at") (show now ++ "\n")) :: IO (Either IOException ())
  either (const (pure ())) pure outcome

-- | Has this lock outlived any landing that could still be holding it?
--
-- Read from the directory's own modification time when the marker is missing,
-- so a lock taken by an older build -- which wrote no marker at all -- is still
-- judged rather than treated as immortal.
lockIsAbandoned :: FilePath -> IO Bool
lockIsAbandoned path = do
  now <- getCurrentTime
  marker <- try (getModificationTime (path </> "held-at")) :: IO (Either IOException UTCTime)
  taken <- case marker of
    Right stamp -> pure (Just stamp)
    Left _ -> do
      fallback <- try (getModificationTime path) :: IO (Either IOException UTCTime)
      pure (either (const Nothing) Just fallback)
  pure (maybe False (\stamp -> diffUTCTime now stamp > abandonedLockAge) taken)

withTargetLock :: FilePath -> String -> String -> IO a -> IO a
withTargetLock root gizmo gadget action =
  tryWithTargetLock root gizmo gadget action >>= \caseResult ->
    case caseResult of
      Just result -> pure result
      Nothing -> fail ("queue-supervisor: submission already active for " ++ gizmo ++ "/" ++ gadget)

-- | Recursive, because the lock now holds the marker that records when it was
-- taken; a plain removeDirectory would refuse a non-empty directory and leave
-- the very lock this exists to clear.
clearLock :: FilePath -> String -> String -> IO Bool
clearLock root gizmo gadget = do
  let path = lockPath root gizmo gadget
  present <- doesDirectoryExist path
  when present (removeDirectoryRecursive path)
  pure present

renderJob :: Job -> String
renderJob job =
  unlines
    ( [ "format=LS_SCRATCHPAD_SUPERVISOR_JOB_V1",
        "gizmo=" ++ jobGizmo job,
        "gadget=" ++ jobGadget job,
        "agent=" ++ jobAgent job,
        "base=" ++ jobBase job,
        "target=" ++ jobTarget job,
        "depth=" ++ show (jobDepth job)
      ]
        ++ maybe [] (\failure -> ["last_failure=" ++ singleLine failure]) (jobLastFailure job)
    )

parseJob :: String -> Either String Job
parseJob body = do
  let fields = map splitField (filter (not . null) (lines body))
      value key = lookup key fields
      required key = maybe (Left ("missing queue job field: " ++ key)) Right (value key)
  format <- required "format"
  unless (format == "LS_SCRATCHPAD_SUPERVISOR_JOB_V1") (Left "unknown queue job format")
  gizmo <- required "gizmo"
  gadget <- required "gadget"
  agent <- required "agent"
  base <- required "base"
  target <- required "target"
  depthText <- required "depth"
  depth <- case reads depthText of
    [(number, "")] | number > (0 :: Int) -> Right number
    _ -> Left "invalid queue job depth"
  pure (Job gizmo gadget agent base target depth (value "last_failure"))

splitField :: String -> (String, String)
splitField row =
  case break (== '=') row of
    (key, '=' : value) -> (key, value)
    (key, _) -> (key, "")

singleLine :: String -> String
singleLine = map (\character -> if character `elem` ['\r', '\n'] then ' ' else character)

token :: String -> String
token = map (\character -> if isAlphaNum character || character `elem` ("-_" :: String) then character else '_')
