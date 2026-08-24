{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module OperationsHost where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Char
import Data.List
import qualified Data.Map.Strict as M
import Data.Maybe
import Data.Time.Clock
import Data.Time.Format
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import System.IO.Error
import ReadWriteAndType.CommandProcessor
import OperationsHost.Base
import OperationsHost.Git
import qualified OperationsHost.Callsign as Callsign
import qualified OperationsHost.DecisionLedger as DecisionLedger
import qualified OperationsHost.Gearbox as Gearbox
import qualified OperationsHost.Parallel as Parallel
import qualified OperationsHost.QueueSupervisor as QueueSupervisor
import qualified OperationsHost.ReplayQueue as ReplayQueue
import qualified OperationsHost.ScratchpadPath as Scratchpad
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd
import qualified Accelerator

data J
  = JObject (M.Map String J)
  | JArray [J]
  | JString String
  | JNumber String
  | JBool Bool
  | JNull
  deriving (Eq, Show)

type Obj = M.Map String J

data VerifiedRoute = VerifiedRoute
  { routeOption :: String,
    routeArgs :: [String],
    routePrecog :: String
  }
  deriving (Eq, Show)

data RouteOptout = RouteOptout
  { routeOptoutOption :: String,
    routeOptoutReason :: String
  }
  deriving (Eq, Show)

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute
      { routeOption = "cog-drift-ignored",
        routeArgs = [],
        routePrecog = "\\s -> s == \"cog-drift-ignored: ok\""
      },
    VerifiedRoute
      { routeOption = "cog-drift-row",
        routeArgs = [],
        routePrecog = "\\s -> s == \"cog-drift-row: ok\""
      },
    VerifiedRoute
      { routeOption = "cog-slash-key",
        routeArgs = [],
        routePrecog = "\\s -> s == \"cog-slash-key: ok\""
      },
    VerifiedRoute
      { routeOption = "cog-guard-patch-coverage",
        routeArgs = [],
        routePrecog = "\\s -> s == \"cog-guard-patch-coverage: ok\""
      },
    VerifiedRoute
      { routeOption = "cog-governance-reachability",
        routeArgs = [],
        routePrecog = "\\s -> s == \"cog-governance-reachability: ok\""
      },
    VerifiedRoute
      { routeOption = "cog-governance-deletion",
        routeArgs = [],
        routePrecog = "\\s -> s == \"cog-governance-deletion: ok\""
      },
    VerifiedRoute
      { routeOption = "cog-governance-workflows",
        routeArgs = [],
        routePrecog = "\\s -> s == \"cog-governance-workflows: ok\""
      },
    VerifiedRoute
      { routeOption = "cog-scratchpad-exclusive",
        routeArgs = [],
        routePrecog = "\\s -> s == \"cog-scratchpad-exclusive: ok\""
      },
    VerifiedRoute
      { routeOption = "cog-governance-gearbox",
        routeArgs = [],
        routePrecog = "\\s -> \"cog-governance-gearbox: ok\" `isInfixOf` s && \"gear-count: 10\" `isInfixOf` s && \"coherence: 0\" `isInfixOf` s && \"mock-detected: ok\" `isInfixOf` s && \"GOV-QUEUE-SUPERVISOR\" `isInfixOf` s && \"GOV-ATOMIC-PLAN-ACCEPTANCE\" `isInfixOf` s"
      }
  ]

routeOptouts :: [RouteOptout]
routeOptouts = []

okTag :: Bool -> String
okTag True = "ok"
okTag False = "failed"

go :: String -> [String] -> IO String
go option args =
  case option of
    "cog-drift-ignored" ->
      pure
        ( if ignoredDrift "machine.gizmo/elliot.wires/dist-newstyle/cache"
            && not (ignoredDrift "machine.gizmo/elliot.wires/projects/elliot/lib/Elliot.hs")
            then "cog-drift-ignored: ok"
            else "cog-drift-ignored: failed"
        )
    "cog-drift-row" ->
      pure
        ( if parseDriftRow " M machine.gizmo/file.hs"
            == Just ("modified", "machine.gizmo/file.hs")
            then "cog-drift-row: ok"
            else "cog-drift-row: failed"
        )
    "cog-slash-key" ->
      pure
        ( if slashKey "machine.gizmo\\elliot.wires\\bin\\elliot.exe"
            == "machine.gizmo/elliot.wires/bin/elliot.exe"
            then "cog-slash-key: ok"
            else "cog-slash-key: failed"
        )
    "cog-guard-patch-coverage" ->
      pure
        ( if not (guardCandidate ["machine.gizmo/file.hs"] ("modified", "machine.gizmo/file.hs"))
            && guardCandidate [] ("modified", "machine.gizmo/file.hs")
            then "cog-guard-patch-coverage: ok"
            else "cog-guard-patch-coverage: failed"
        )
    "cog-governance-reachability" ->
      pure
        ( if blobListedInObjects "abc" "abc path/file.hs\ndef other\n"
              && not (blobListedInObjects "abc" "def path/file.hs\n")
            then "cog-governance-reachability: ok"
            else "cog-governance-reachability: failed"
        )
    "cog-governance-deletion" ->
      pure
        ( if governedDeletionTarget "machine.gizmo" "machine.gizmo/x.hs" == Just "machine.gizmo/x.hs"
              && governedDeletionTarget "machine.gizmo" "other.gizmo/x.hs" == Nothing
              && governedDeletionTarget "machine.gizmo" "machine.gizmo" == Nothing
            then "cog-governance-deletion: ok"
            else "cog-governance-deletion: failed"
        )
    "cog-governance-workflows" ->
      pure
        ( if Parallel.workflowCandidates ["llambda-builds.json", "llambda-full-verification.json", "notes.txt"]
              == ["llambda-builds", "llambda-full-verification"]
            then "cog-governance-workflows: ok"
            else "cog-governance-workflows: failed"
        )
    "cog-scratchpad-exclusive" -> cogScratchpadExclusive
    "cog-governance-gearbox" -> do
      maturity <- Gearbox.inspectGovernanceGearbox
      let failures = Gearbox.maturityFailures maturity
          countOk = Gearbox.maturityGearCount maturity >= Gearbox.maturityGearFloor maturity
          mutationOk = Gearbox.mutationDetected maturity
          ok = countOk && null failures && mutationOk
      pure $
        unlines
          [ "cog-governance-gearbox: " ++ okTag ok,
            "gear-count: " ++ show (Gearbox.maturityGearCount maturity),
            "gear-floor: " ++ show (Gearbox.maturityGearFloor maturity),
            "coherence: " ++ show (length failures),
            "mock-detected: " ++ okTag mutationOk,
            "decision-ids: " ++ unwords (map DecisionLedger.decisionId DecisionLedger.decisions)
          ]
    _ -> do
      dispatch (stripForks (option : args))
        `catch` \(e :: SomeException) -> do
          RW.putStrLnErr (show e)
          throwIO e
      pure ("operations-hs " ++ option ++ " ok")

cliMain :: IO ()
cliMain = do
  -- Crash/land run with stdout piped into the connector. The default block
  -- buffer holds every "[n/6]" line until the process exits, so the REPL shows
  -- only "starting llambda-micron" and looks hung.
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  getArgs >>= \argv ->
    case argv of
      [] -> fail "missing operations-hs option"
      (option : args) -> go option args >>= RW.putStrLn

stripForks :: [String] -> [String]
stripForks ("forks" : rest) = rest
stripForks xs = xs

dispatch :: [String] -> IO ()
dispatch ("gadget-init" : gizmo : gadget : _) = gadgetInit gizmo gadget
dispatch ("gadget-sync-all" : gizmo : gadget : _) = do
  root <- getCurrentDirectory
  fetchOrigin root
  let target = targetRef gizmo gadget
  roster <- readRoster root
  forM_ roster $ \a ->
    forceAlign root (gadgetAgentBranch gizmo gadget a) target

{- PROVENANCE ????????????????????????????????? agent insult (July 2026), preserved, not active.

   An agent imposed conventional lane-sync semantics on gadget-sync-all:
   laneSafeToAlign refused sync when a lane had diverged commits not captured
   through replay/amalgamation. That contradicts machine.gizmos/write-protected-
   file-do-not-edit.txt point 2: Forks lanes are designed for forcible overwrite
   by the accepted target; safety belongs in capture, replay, scratchpads, and
   derived diffs ????????????????????????????????? not sync refusal.

   Reinstatement is precluded: it rewrites Forks semantics, treats disposable
   agent lanes as protected branches, and substitutes git ancestry policy for
   the governed replay machinery.

   Active behaviour restores unconditional forceAlign (inbox/original path).

dispatch ("gadget-sync-all" : gizmo : gadget : _) = do
  root <- getCurrentDirectory
  fetchOrigin root
  let target = targetRef gizmo gadget
  roster <- readRoster root
  forM_ roster $ \a -> do
    let branch = gadgetAgentBranch gizmo gadget a
    safe <- laneSafeToAlign root branch target
    case safe of
      Left err -> fail err
      Right () -> forceAlign root branch target

laneRemoteRef :: String -> String
laneRemoteRef branch = "origin/" ++ branch

laneSafeToAlign :: FilePath -> String -> String -> IO (Either String ())
laneSafeToAlign root branch source = do
  let remote = laneRemoteRef branch
  exists <- refExists root remote
  if not exists
    then pure (Right ())
    else do
      src <- bestRef root source
      branchOid <- commitOf root remote
      srcOid <- commitOf root src
      if branchOid == srcOid
        then pure (Right ())
        else do
          (code, _, _) <-
            Cmd.captureIn (Just root) "git" ["merge-base", "--is-ancestor", remote, src]
          if code == ExitSuccess
            then pure (Right ())
            else
              pure $
                Left
                  ( "dirty lane: "
                      ++ branch
                      ++ " has uncaptured commits; refuse gadget-sync-all (capture or replay first)"
                  )
-}

dispatch ("gadget-land-json-file" : gizmo : gadget : agent : file : _) =
  withGadgetSubmissionLock gizmo gadget (gadgetLandJsonFile gizmo gadget agent file)
dispatch ("scratchpad-land-json-file" : gizmo : gadget : agent : file : rest) =
  withGadgetSubmissionLock gizmo gadget (scratchpadLandJsonFile gizmo gadget agent file rest)
dispatch ("callsign-say" : agent : rest) = callsignSay agent (unwords rest)
dispatch ["callsign-read"] = callsignRead
dispatch ["callsign-handle", agent, handle] = callsignHandle agent handle
dispatch ["agent-list"] = agentList
dispatch ("agent-add" : names) = agentAdd names
dispatch ("agent-remove" : names) = agentRemove names
dispatch ("ensure-agent-lane" : gizmo : gadget : agent : _) =
  ensureAgentLane gizmo gadget agent
dispatch ("ensure-agent-lanes" : gizmo : gadget : rest) =
  mapM_ (ensureAgentLane gizmo gadget) (laneAgentNames rest)
dispatch ("delete-agent-lane" : gizmo : gadget : agent : _) =
  deleteAgentLane gizmo gadget agent
dispatch ("delete-agent-lanes" : gizmo : gadget : rest) =
  mapM_ (deleteAgentLane gizmo gadget) (laneAgentNames rest)
dispatch ("gadget-accept-epoch" : gizmo : gadget : agent : _) =
  withGadgetSubmissionLock gizmo gadget (gadgetAcceptEpoch gizmo gadget agent)
dispatch ("gadget-promote" : gizmo : gadget : _) =
  withGadgetSubmissionLock gizmo gadget (gadgetPromote gizmo gadget)
-- The active collection is passed explicitly rather than taken from the working
-- directory: both operations run most of their stages inside a dedicated clone,
-- so the directory they are invoked from is not the tree they finish by writing.
dispatch ("gadget-land" : active : gizmo : gadget : agent : file : rest) =
  gadgetLand active gizmo gadget agent file (landProfile rest)
dispatch ("gadget-crash" : active : gizmo : gadget : agent : file : rest) =
  gadgetCrash active gizmo gadget agent file (landProfile rest)
dispatch ["scratchpad-open", gizmo, gadget, agent] = scratchpadOpen gizmo gadget agent
dispatch ("scratchpad-submit" : gizmo : gadget : agent : rest) = scratchpadSubmit gizmo gadget agent rest
dispatch ["scratchpad-renew", gizmo, gadget, agent] = scratchpadRenew gizmo gadget agent
dispatch ("scratchpad-enqueue" : gizmo : gadget : agent : rest) = scratchpadEnqueue gizmo gadget agent rest
dispatch ["scratchpad-queue", gizmo, gadget, agent] = scratchpadQueue gizmo gadget agent
dispatch ("scratchpad-supervise" : gizmo : gadget : rest) = scratchpadSupervise gizmo gadget rest
dispatch ["queue-quiesce"] = queueQuiesce
dispatch ("scratchpad-list" : _) = scratchpadList
dispatch ("drift-accept" : agent : _) = driftAccept agent
dispatch ("worktree-guard" : rest) = worktreeGuardCli rest
dispatch ("worktree-sync" : rest) = worktreeSyncCli rest
dispatch ("worktree-drift" : rest) = worktreeDriftCli rest
dispatch ("replay-plan" : rest) = replayPlanCli rest
dispatch ("amalgamate-all" : rest) = amalgamateCli rest
dispatch ("github-remote-set" : url : _) = githubRemoteSet url
dispatch ("github-push" : _) = githubPush
dispatch ("github-pull" : _) = githubPull
dispatch other = fail ("unknown operations command: " ++ unwords other)

-- | Announce a landing on the callsign channel.
--
-- The descriptor is the patch's own title, so the message says what landed
-- rather than only that something did. A failure to announce must not fail the
-- landing: the work is already promoted by this point, and losing the chatter
-- is a far smaller loss than reporting a completed landing as failed.
announceLanding :: FilePath -> String -> String -> String -> FilePath -> IO ()
announceLanding active agent gizmo gadget patch = do
  descriptor <- patchDescriptor patch
  touched <- patchPaths patch
  views <- Parallel.landingViews gizmo gadget agent touched
  let body =
        intercalate
          "\n\n"
          ( Callsign.landingAnnouncement agent gizmo gadget descriptor
              : map (Parallel.announcement agent gizmo gadget) views
          )
      kind =
        if any (not . null . Parallel.planTrespasses) views
          then "collision"
          else "landing"
  outcome <- try (publishCallsignMessage active agent kind body)
  case outcome :: Either SomeException Callsign.Message of
    Left problem -> RW.putStrLn ("  callsign announcement skipped: " ++ show problem)
    Right _ -> RW.putStrLn ("  callsign: " ++ kind ++ " recorded for " ++ agent)

-- | The paths a patch touches, for checking against the plan's ownership.
patchPaths :: FilePath -> IO [String]
patchPaths patch = do
  outcome <- try (RW.readFileStrict patch) :: IO (Either SomeException String)
  pure $ case outcome of
    Left _ -> []
    Right text -> length text `seq` map slashKey (extractStringFields "path" text)

-- | The patch's title, for the announcement.
patchDescriptor :: FilePath -> IO String
patchDescriptor patch = do
  outcome <- try (RW.readFileStrict patch) :: IO (Either SomeException String)
  pure $ case outcome of
    Left _ -> "patch"
    Right text ->
      length text `seq` case firstStringField "title" text of
        Just title | not (null (trim title)) -> trim title
        _ -> "patch"

-- | Say something on the callsign channel.
--
-- The channel is published straight away rather than waiting for a landing:
-- chatter is only useful to the other agents while it is current, and it is not
-- source, so it has no lane and no amalgamation to wait for.
callsignSay :: String -> String -> IO ()
callsignSay agent text = do
  root <- getCurrentDirectory
  message <- publishCallsignMessage root agent "chat" text
  RW.putStrLn (Callsign.messageHandle message ++ ": " ++ Callsign.messageText message)

callsignRead :: IO ()
callsignRead = do
  root <- getCurrentDirectory
  messages <- withCallsignChannel root Callsign.readChannel
  if null messages
    then RW.putStrLn "callsign channel is empty"
    else mapM_ (\(name, text) -> RW.putStrLn ("--- " ++ name) >> RW.putStr text) messages

callsignHandle :: String -> String -> IO ()
callsignHandle agent handle = do
  root <- getCurrentDirectory
  withCallsignChannel root $ \channel -> do
    Callsign.setHandle channel (cleanName agent) (cleanName handle)
    publishCallsign channel ("callsign: handle for " ++ agent)
  RW.putStrLn (agent ++ " speaks as " ++ handle)

publishCallsignMessage :: FilePath -> String -> String -> String -> IO Callsign.Message
publishCallsignMessage root agent kind body =
  withCallsignChannel root $ \channel -> do
    message <- Callsign.post channel agent kind body
    publishCallsign channel ("callsign: " ++ Callsign.messageHandle message ++ " " ++ kind)
    pure message

-- | Commit and push the channel on its independent remote branch.
publishCallsign :: FilePath -> String -> IO ()
publishCallsign channel subject = do
  git_ channel ["add", "--", Callsign.callsignChatRel]
  staged <- gitMaybe channel ["diff", "--cached", "--name-only", "--", Callsign.callsignChatRel]
  case staged of
    Just changed | not (null (trim changed)) -> do
      git_ channel ["-c", "user.name=Callsign", "-c", "user.email=callsign@local", "commit", "-q", "-m", subject]
      pushed <- gitMaybe channel ["push", "-q", "origin", "HEAD:refs/heads/callsign"]
      case pushed of
        Just _ -> pure ()
        Nothing -> do
          git_ channel ["pull", "--rebase", "-q", "origin", "callsign"]
          git_ channel ["push", "-q", "origin", "HEAD:refs/heads/callsign"]
    _ -> pure ()

-- | A checkout of the callsign branch, kept between landings.
--
-- This used to clone the whole governed repository into a fresh temporary
-- directory and delete it again on the way out, so every landing paid a full
-- clone -- around six seconds and three hundred megabytes -- to publish one
-- short message, and threw the result away so the next landing would pay it
-- again.
--
-- Two changes. The checkout lives under .forks and survives, so all but the
-- first landing is a fetch. And the clone asks for no file contents up front:
-- callsign needs one small branch, not the history of every artefact this
-- collection has ever built, and git fetches the few blobs it actually touches
-- on demand.
--
-- Kept rather than bracketed, which means an interrupted landing leaves the
-- directory behind. That is safe here because it is a cache and is treated as
-- one: the fetch and the forced checkout below reset it to the remote's state
-- before anything reads it.
withCallsignChannel :: FilePath -> (FilePath -> IO a) -> IO a
withCallsignChannel root action = acquire >>= action
  where
    acquire = do
      remote <- trimWhitespace <$> git root ["remote", "get-url", "origin"]
      let work = root </> forksDir </> "callsign"
      cloned <- doesDirectoryExist (work </> ".git")
      if cloned
        then do
          git_ work ["remote", "set-url", "origin", remote]
          git_ work ["fetch", "-q", "--prune", "origin"]
        else do
          present <- doesDirectoryExist work
          when present (safeRemoveDir work)
          createDirectoryIfMissing True (takeDirectory work)
          git_ (takeDirectory work) ["clone", "-q", "--filter=blob:none", remote, work]
      exists <- refExists work "origin/callsign"
      git_ work ["checkout", "-q", "-B", "callsign", if exists then "origin/callsign" else "origin/main"]
      pure work

-- | Show the roster this collection runs.
agentList :: IO ()
agentList = do
  root <- getCurrentDirectory
  roster <- readRoster root
  mapM_ RW.putStrLn roster

-- | Add agents to the roster.
--
-- Adding a name does not create its lanes: those are made on demand when the
-- agent first lands, and by gadget-init for gadgets that already exist. What it
-- does do is bring the agent into every future amalgamation, which is what makes
-- their work reach integration at all.
agentAdd :: [String] -> IO ()
agentAdd names
  | null names = fail "agent-add expects at least one agent name"
  | otherwise = do
      root <- getCurrentDirectory
      mapM_ (\name -> pure (cleanName name)) names
      roster <- readRoster root
      let added = [name | name <- names, name `notElem` roster]
      writeRoster root (roster ++ added)
      RW.putStrLn ("agent-add: roster is now " ++ unwords (roster ++ added))

-- | Remove agents from the roster.
--
-- The lane branches are left alone. Removing someone stops their lane being
-- amalgamated into future landings, but does not discard work they already
-- landed, and does not destroy the branch: deleting a lane is delete-agent-lane,
-- deliberately a separate and more destructive act.
agentRemove :: [String] -> IO ()
agentRemove names
  | null names = fail "agent-remove expects at least one agent name"
  | otherwise = do
      root <- getCurrentDirectory
      roster <- readRoster root
      let kept = [name | name <- roster, name `notElem` names]
      when (null kept) (fail "refusing to empty the roster: at least one agent must remain")
      writeRoster root kept
      RW.putStrLn ("agent-remove: roster is now " ++ unwords kept)

-- Create or force-align one disposable gadget agent lane to current integration.
ensureAgentLane :: String -> String -> String -> IO ()
ensureAgentLane gizmo gadget agent = do
  root <- getCurrentDirectory
  fetchOrigin root
  let branch = gadgetAgentBranch gizmo gadget agent
  forceAlign root branch (targetRef gizmo gadget)
  RW.putStrLn ("ensure-agent-lane: ok " ++ branch)

-- Delete a disposable gadget agent lane (remote and local refs).
deleteAgentLane :: String -> String -> String -> IO ()
deleteAgentLane gizmo gadget agent = do
  root <- getCurrentDirectory
  fetchOrigin root
  let branch = gadgetAgentBranch gizmo gadget agent
      remote = "origin/" ++ branch
  remoteExists <- refExists root remote
  when remoteExists $ git_ root ["push", "-q", "origin", "--delete", branch]
  localExists <- refExists root branch
  when localExists $ git_ root ["branch", "-D", branch]
  RW.putStrLn ("delete-agent-lane: ok " ++ branch)

laneAgentNames :: [String] -> [String]
laneAgentNames argv =
  case valuesAfter "--agents" argv of
    [] -> filter (not . null) argv
    xs -> xs


gadgetAcceptanceIndexPath :: String -> String -> FilePath
gadgetAcceptanceIndexPath gizmo gadget =
  "forks/acceptance/gadgets/" ++ cleanName gizmo ++ "/" ++ cleanName gadget ++ "/index.json"

gadgetAcceptanceAgentPath :: String -> String -> String -> FilePath
gadgetAcceptanceAgentPath gizmo gadget agent =
  "forks/acceptance/gadgets/"
    ++ cleanName gizmo
    ++ "/"
    ++ cleanName gadget
    ++ "/agents/"
    ++ cleanName agent
    ++ ".json"

-- Gadget commands

gadgetInit :: String -> String -> IO ()
gadgetInit gizmo gadget = do
  root <- getCurrentDirectory
  fetchOrigin root
  forceAlign root (integrationBranch gizmo gadget) mainRef
  roster <- readRoster root
  forM_ roster $ \a -> forceAlign root (gadgetAgentBranch gizmo gadget a) (targetRef gizmo gadget)

gadgetLandJsonFile :: String -> String -> String -> FilePath -> IO ()
gadgetLandJsonFile gizmo gadget agent file = do
  root <- getCurrentDirectory
  payload <- parseJsonFile file
  let agentName = cleanName agent
      laneBranch = gadgetAgentBranch gizmo gadget agentName
      laneRef = "origin/" ++ laneBranch
      integration = targetRef gizmo gadget
  -- Amortize identity: land agent must match payload agent when present.
  case stringMaybe "agent" payload of
    Just payloadAgent
      | cleanName payloadAgent /= agentName ->
          fail
            ( "land agent "
                ++ show agentName
                ++ " does not match payload agent "
                ++ show payloadAgent
                ++ "; agents must land on their named lane"
            )
    _ -> pure ()
  fetchOrigin root
  -- Ensure the named lane exists before landing onto it.
  laneExists <- refExists root laneRef
  unless laneExists $ forceAlign root laneBranch integration
  w <- worktree root ("json-imports" </> agentName) laneRef
  applyPayload w payload
  appendLedger w ("forks/replay-ledger/gadgets/" ++ gizmo ++ "/" ++ gadget ++ "/" ++ agentName ++ ".json") agentName payload laneBranch
  git_ w ["add", "-A"]
  changed <- git w ["diff", "--cached", "--name-status"]
  when (null changed) (fail "JSON patch produced no file changes")
  git_ w ["-c", "user.name=Forks", "-c", "user.email=forks@local", "commit", "-q", "-m", "Import " ++ agentName ++ " JSON submission"]
  -- Push to the agent's named lane only (not integration). Amalgamate later.
  git_ w ["push", "-q", "origin", "HEAD:refs/heads/" ++ laneBranch]
  removeWorktree root w
  fetchOrigin root
  RW.putStrLn ("gadget-land-json-file: ok lane=" ++ laneBranch)

-- | Land a received JSON patch underneath the current scratchpad replay.
--
-- The downloaded patch belongs on main, while anything already in the pad is
-- the agent's current replay and must stay above it. Applying the JSON directly
-- in the pad would reverse that order and submitting would accidentally sweep
-- the current replay into the receipt. Instead the pad is first brought onto
-- the current accepted base, the JSON is landed on the named lane, and normal
-- amalgamation distributes that accepted underlay to every open scratchpad.
scratchpadLandJsonFile :: String -> String -> String -> FilePath -> [String] -> IO ()
scratchpadLandJsonFile gizmo gadget agent file rest = do
  root <- getCurrentDirectory
  payload <- parseJsonFile file
  let agentName = cleanName agent
  case stringMaybe "agent" payload of
    Just payloadAgent
      | cleanName payloadAgent /= agentName ->
          fail
            ( "land agent "
                ++ show agentName
                ++ " does not match payload agent "
                ++ show payloadAgent
                ++ "; agents must land on their named lane"
            )
    _ -> pure ()
  open <- scratchpadIsOpen root gizmo gadget agentName
  if open
    then RW.putStrLn ("scratchpad-land-json-file: preserving current replay in " ++ gizmo ++ "/" ++ gadget ++ "/" ++ agentName)
    else do
      RW.putStrLn ("scratchpad-land-json-file: opening scratchpad for " ++ gizmo ++ "/" ++ gadget ++ "/" ++ agentName)
      scratchpadOpen gizmo gadget agentName
  expectedMain <- requireMainAtLatestAmalgamation root gizmo gadget
  renewScratchpadOnto gizmo gadget agentName (targetRef gizmo gadget)
  forceAlign root (gadgetAgentBranch gizmo gadget agentName) (targetRef gizmo gadget)
  RW.putStrLn ("scratchpad-land-json-file: landing accepted underlay " ++ file)
  gadgetLandJsonFile gizmo gadget agentName file
  requireUnchangedSubmissionBase root gizmo gadget expectedMain
  epochOpen <- gadgetAcceptanceEpochOpen root gizmo gadget
  if epochOpen
    then gadgetAcceptEpoch gizmo gadget agentName
    else RW.putStrLn "scratchpad-land-json-file: no acceptance epoch yet; first amalgamation will open it"
  requireMainCommit root expectedMain
  -- On by default: a patch that cannot compile must be refused, not landed and
  -- then discovered. Landing first meant a bad patch reached main and broke the
  -- next build for everything else, and the collection cannot ship a site from
  -- a tree that will not compile.
  --
  -- It was briefly opt-in, because an early verify command named the project
  -- from the wrong directory and so refused everything, including the cleanup
  -- that would have repaired the tree. That was a fault in the verifier rather
  -- than in verifying. --no-verify-build remains for the case it recurs: a
  -- broken gate must never be the reason a repair cannot land.
  verification <-
    if notElem "--no-verify-build" rest
      then do
        touched <- patchPaths file
        packages <- packagesTouchedBy root touched
        if null packages
          then do
            RW.putStrLn "scratchpad-land-json-file: no package sources touched; nothing to compile"
            pure []
          else do
            RW.putStrLn ("scratchpad-land-json-file: verifying " ++ unwords packages ++ " in the amalgamation worktree")
            pure ["--verify-command", gadgetVerifyCommand root gizmo gadget packages]
      else pure []
  amalgamateGadget (["--agents", agentName, "--apply"] ++ verification) gizmo gadget
  requireMainCommit root expectedMain
  gadgetPromote gizmo gadget
  -- Materialise the promotion into the live collection before reporting
  -- success, exactly as 'scratchpadSubmit' does.
  --
  -- Without this the landing path promoted and returned, and micron then
  -- compiled the checkout it already had -- which did not contain what had just
  -- landed. A patch could therefore introduce a file that cannot compile, reach
  -- origin/main intact, and still be reported as "landed and built", because
  -- the bytes that would have failed were never written into the tree the build
  -- ran on. Promotion is not complete while origin/main and the installer
  -- target describe different source trees.
  promotedMain <- commitOf root mainRef
  propagatePromotedPaths root expectedMain promotedMain
  RW.putStrLn ("scratchpad-land-json-file: complete; accepted underlay promoted and current replays retained")

-- | Compile a landing inside the amalgamation worktree, before anything moves.
--
-- A patch that cannot compile must not be able to break the collection. The
-- landing path promoted first and compiled afterwards, so a bad patch reached
-- origin/main and then the installer target, and the next installer run failed
-- on it -- which matters because installation is part of site deployment, so a
-- probe could stop a deployment that had nothing to do with it.
--
-- 'amalgamateGadget' already has the quarantine: it applies the patch in a
-- disposable worktree and runs the verify command there before it stages,
-- commits, or pushes anything, and 'runShell' fails with the captured output on
-- a non-zero exit. So a failing build aborts the amalgamation with the
-- integration ref and main both untouched, and the compiler's own message
-- travels back as the landing error for 'diagnosticsOf' to read.
--
-- Verification is cabal rather than the collection's own toolchain because the
-- worktree is a bare checkout: binaries are not tracked, so garrage, gofur and
-- wires are simply absent there, and a junction-resolved program path would
-- point into an empty bin directory. The generated cabal.project is tracked and
-- names its packages relatively, so cabal resolves the whole gadget from source
-- inside the worktree with nothing installed.
--
-- Only the packages the patch touches are named. Compilation in this collection
-- is modular by construction -- a gadget is a boundary, a package is the unit,
-- and a gadget's project lists its packages separately rather than presenting
-- one tree -- so verifying by building the whole gadget would discard that and
-- charge every patch for all of it. Cabal still pulls each named package's own
-- dependency closure from the junction-generated project, so the unit compiles
-- against exactly what the authority grants it and nothing wider.
--
-- The build directory is kept short and stable per gadget: short because these
-- worktree paths are already deep and Windows still has a 260-character
-- ceiling, and stable so the next landing is incremental rather than a cold
-- rebuild.
-- Run from the project directory rather than passing --project-file. Cabal
-- resolves a project's package locations against the working directory, not
-- against the file it was handed, so naming the project from the worktree root
-- reported every package in it as missing.
gadgetVerifyCommand :: FilePath -> String -> String -> [String] -> String
gadgetVerifyCommand root gizmo gadget packages =
  "cd "
    ++ shellQuote (gizmo ++ ".gizmo" </> gadget ++ ".wires" </> "projects")
    ++ " && cabal build --ghc-options=-w "
    ++ unwords (map shellQuote packages)
    ++ " --builddir="
    ++ shellQuote (takeDirectory root </> ".builds" </> "verify" </> (gizmo ++ "-" ++ gadget))

shellQuote :: String -> String
shellQuote value = "\"" ++ value ++ "\""

-- | The cabal packages a patch touches, by declared name.
--
-- The payload already states which files it carries, and a file belongs to the
-- nearest package above it, so the units to rebuild follow from the patch
-- rather than from the gadget. A path that resolves to no package -- notes,
-- authority files, generated lifecycle artefacts -- contributes nothing, and a
-- patch touching only those compiles nothing at all.
packagesTouchedBy :: FilePath -> [FilePath] -> IO [String]
packagesTouchedBy root paths = do
  owners <- mapM (owningPackageName root) paths
  metadata <- concat <$> mapM (buildMetadataPackages root) paths
  pure (nub ([name | Just name <- owners] ++ metadata))

-- | The packages a build-metadata change governs.
--
-- 'owningPackageName' climbs from a file towards the nearest .cabal, which
-- answers nothing for a cabal.project: it sits above the packages rather than
-- inside one, so a change to it resolved to no package and the landing printed
-- "no package sources touched; nothing to compile". A patch could therefore
-- edit the file that decides what the project builds and be verified without
-- building anything -- and the patch that exposed this did exactly that, adding
-- the entry without which the package does not resolve at all.
--
-- So a project file verifies the packages beneath it. That is the check that
-- has teeth here: a cabal.project which omits a package makes @cabal build@ of
-- that package fail outright, which is the failure the change exists to fix.
buildMetadataPackages :: FilePath -> FilePath -> IO [String]
buildMetadataPackages root path
  | not (isBuildMetadata (takeFileName (slashKey path))) = pure []
  | otherwise = declaredPackagesUnder root (takeDirectory (pathFromGit path))

isBuildMetadata :: String -> Bool
isBuildMetadata name =
  map toLower name `elem` ["cabal.project", "cabal.project.local", "cabal.project.freeze"]

-- | Every package declared beneath a directory, by declared name.
--
-- Bounded, and generated directories are skipped: the tree below a projects
-- directory holds build output whose depth is unbounded, and none of it
-- declares a package anyone can build.
declaredPackagesUnder :: FilePath -> FilePath -> IO [String]
declaredPackagesUnder root relative = walk (4 :: Int) (root </> relative)
  where
    walk depth dir
      | depth < 0 = pure []
      | otherwise = do
          present <- doesDirectoryExist dir
          if not present
            then pure []
            else do
              names <- listDirectory dir
              here <-
                mapM
                  (cabalNameIn dir)
                  [name | name <- sort names, takeExtension name == ".cabal"]
              subdirectories <-
                filterM
                  (doesDirectoryExist . (dir </>))
                  [name | name <- sort names, name `notElem` generatedDirectories, take 1 name /= "."]
              deeper <- mapM (walk (depth - 1) . (dir </>)) subdirectories
              pure ([name | Just name <- here] ++ concat deeper)

cabalNameIn :: FilePath -> FilePath -> IO (Maybe String)
cabalNameIn directory cabalFile = do
  text <- RW.readFileStrict (directory </> cabalFile)
  length text `seq` pure (cabalDeclaredName text)

-- | The package owning a path: the nearest ancestor directory holding a .cabal.
--
-- Resolved against the live checkout rather than the payload, because the
-- package a file joins already exists there. A patch that introduces an
-- entirely new package resolves to nothing and is not verified here; it has no
-- prior build to be incremental against and belongs to the installer's pass.
owningPackageName :: FilePath -> FilePath -> IO (Maybe String)
owningPackageName root path = climb (takeDirectory (pathFromGit path))
  where
    climb dir
      | null dir || dir == "." || dir == "/" = pure Nothing
      | otherwise = do
          let absolute = root </> dir
          present <- doesDirectoryExist absolute
          names <- if present then listDirectory absolute else pure []
          -- Every descriptor in the directory is consulted, not just the first.
          -- A directory can carry more than one .cabal -- that is how the probe
          -- patches broke the build -- and the stray one sorted ahead of the
          -- real package and declared no name, so taking the first silently
          -- resolved the package to nothing and skipped its verification.
          declared <- mapM (declaredNameIn absolute) [name | name <- sort names, takeExtension name == ".cabal"]
          case [name | Just name <- declared] of
            (name : _) -> pure (Just name)
            [] -> climb (takeDirectory dir)
    declaredNameIn absolute cabalFile = do
      text <- RW.readFileStrict (absolute </> cabalFile)
      length text `seq` pure (cabalDeclaredName text)

cabalDeclaredName :: String -> Maybe String
cabalDeclaredName text =
  case [ trimWhitespace rest
       | line <- lines text,
         Just rest <- [stripPrefix "name:" (dropWhile isSpace line)]
       ] of
    (name : _) | not (null name) -> Just name
    _ -> Nothing

gadgetAcceptEpoch :: String -> String -> String -> IO ()
gadgetAcceptEpoch gizmo gadget agent = do
  root <- getCurrentDirectory
  fetchOrigin root
  let integration = targetRef gizmo gadget
      laneRef = "origin/" ++ gadgetAgentBranch gizmo gadget agent
  indexText <- gitRawMaybe root ["show", integration ++ ":" ++ gadgetAcceptanceIndexPath gizmo gadget]
  requiredCommit <- case indexText >>= firstStringField "required_commit" of
    Nothing -> fail "no amalgamation acceptance epoch is open"
    Just commit -> pure commit
  epochNo <- case indexText >>= firstNumberField "current_epoch" of
    Nothing -> fail "no amalgamation acceptance epoch is open"
    Just epoch -> pure (parseNat epoch)
  synced <- refDescendsFrom root requiredCommit laneRef
  unless synced $
    fail
      ( "lane "
          ++ agent
          ++ " is not synchronized to "
          ++ requiredCommit
          ++ "; sync the lane before accepting the most recent amalgamation"
      )
  now <- nowIso
  w <- worktree root ("acceptance" </> "accept-" ++ gizmo ++ "-" ++ gadget ++ "-" ++ agent) integration
  writeAcceptanceAgent w gizmo gadget agent epochNo requiredCommit now True
  git_ w ["add", "-A"]
  diff <- git w ["diff", "--cached", "--name-status"]
  unless (null diff) $ do
    git_ w ["-c", "user.name=Forks", "-c", "user.email=forks@local", "commit", "-q", "-m", "Accept amalgamation epoch " ++ show epochNo ++ " for " ++ agent]
    git_ w ["push", "-q", "origin", "HEAD:refs/heads/" ++ integrationBranch gizmo gadget]
  removeWorktree root w

gadgetPromote :: String -> String -> IO ()
gadgetPromote gizmo gadget = do
  root <- getCurrentDirectory
  -- An interrupted promotion can remove its directory while leaving the git
  -- worktree registry entry behind. Promotion is a recovery boundary, so prune
  -- that stale registration here rather than requiring a manual git repair.
  git_ root ["worktree", "prune", "--expire", "now"]
  fetchOrigin root
  let source = targetRef gizmo gadget
  w <- worktree root ("promotions" </> gizmo ++ "-" ++ gadget) source
  stampPromotion w gizmo gadget
  git_ w ["push", "-q", "origin", "HEAD:refs/heads/main"]
  removeWorktree root w

-- | The landing profile, defaulting the way the scripts did.
landProfile :: [String] -> String
landProfile argv = maybe "quick" id (option "--profile" argv)


-- | Drop a promotion worktree left behind by an interrupted run.
clearPromotionWorktree :: FilePath -> FilePath -> IO ()
clearPromotionWorktree work promotion = do
  git_ work ["worktree", "remove", "--force", promotion]
    `catch` \(_ :: SomeException) -> pure ()
  git_ work ["worktree", "prune", "--expire", "now"]
  present <- doesDirectoryExist promotion
  when present (safeRemoveDir promotion)

-- | Governed state a landing writes outside any gizmo directory.
--
-- Acceptance epochs, the replay ledger and the promotion history all live at the
-- collection root, so refreshing only the gizmo left them promoted in the
-- governed repository but missing from the working tree. Git then reported them
-- as local deletions, and the worktree guard -- correctly refusing to destroy
-- what looks like unlanded work -- blocked the next landing. Every landing
-- poisoned the one after it.
--
-- These are exactly the files the landing itself just wrote, so bringing them
-- back is finishing the operation rather than reaching beyond it.
governedBookkeeping :: [FilePath]
governedBookkeeping = ["forks", "docs" </> "forks", Callsign.callsignChatRel]

refreshGovernedBookkeeping :: FilePath -> FilePath -> IO ()
refreshGovernedBookkeeping work active =
  forM_ governedBookkeeping $ \relative -> do
    present <- doesDirectoryExist (work </> relative)
    when present $ do
      createDirectoryIfMissing True (active </> relative)
      mergeDirectory (work </> relative) (active </> relative)


-- | Materialise deletions named by the landed patch in the live gizmo.
--
-- The ordinary refresh is a merge-copy because the live gizmo also carries
-- generated junctions and build products which are not present in Git. Mirroring
-- the directory would delete those. A patch deletion is different: it is an
-- explicit governed decision, already covered by the worktree guard, so it can
-- be removed precisely without guessing which absent paths are generated.
-- LLAMBDA-DESIGN:GOV-PATCH-DELETION
refreshPatchDeletions :: FilePath -> FilePath -> FilePath -> IO ()
refreshPatchDeletions active gizmoDir patch = do
  payload <- parseJsonFile patch
  forM_ (arrayAt "files" payload) $ \item ->
    when (stringAt "op" item == "delete") $ do
      let governed = cleanRelPath (stringAt "path" item)
      case governedDeletionTarget gizmoDir governed of
        Just relative -> do
              let target = active </> pathFromGit relative
              directory <- doesDirectoryExist target
              file <- doesFileExist target
              when directory (removeDirectoryRecursive target)
              when file (removeFile target)
        _ ->
          fail
            ( "patch deletion is outside the target gizmo "
                ++ gizmoDir
                ++ ": "
                ++ governed
            )

governedDeletionTarget :: FilePath -> FilePath -> Maybe FilePath
governedDeletionTarget gizmoDir governed =
  case splitSlash governed of
    (owner : rest)
      | owner == gizmoDir && not (null rest) -> Just governed
    _ -> Nothing

-- | Land a JSON patch through the full governed sequence.
--
-- This is the whole of land.bat. Each stage is announced as it starts so a
-- failure names the stage it failed at, which is what made the batch version
-- diagnosable and is worth keeping.
gadgetLand :: FilePath -> String -> String -> String -> FilePath -> String -> IO ()
gadgetLand active gizmo gadget agent patch profile =
  QueueSupervisor.withTargetLock active gizmo gadget (gadgetLandUnlocked active gizmo gadget agent patch profile)

gadgetLandUnlocked :: FilePath -> String -> String -> String -> FilePath -> String -> IO ()
gadgetLandUnlocked active gizmo gadget agent patch profile = do
  let origin = governedOrigin active
      gadgetBranch = integrationBranch gizmo gadget
      tmpBranch = "land-" ++ cleanName gizmo ++ "-" ++ cleanName gadget
      gizmoDir = gizmo ++ ".gizmo"
  temp <- getTemporaryDirectory
  -- One work directory per lane. A single shared clone was fine while landing
  -- was one person at a time, but two lanes landing at once would each reset it
  -- to main and clean it underneath the other. Naming it after the agent keeps
  -- concurrent lanes from touching each other's checkout.
  let work = temp </> ("machine-gizmos-land-worktree-" ++ cleanName agent)
      promotion = work </> forksDir </> "promotions" </> gizmo ++ "-" ++ gadget
  requireGovernedInputs patch origin
  RW.putStrLn ("landing " ++ gizmo ++ "/" ++ gadget ++ " agent " ++ agent ++ " profile " ++ profile)

  RW.putStrLn "[0/12] guard unlanded work"
  withCurrentDirectory active $
    worktreeGuardCli
      [ "--patch", patch,
        "--gizmo", gizmo,
        "--gadget", gadget,
        "--agent", agent
      ]

  RW.putStrLn "[1/12] prepare dedicated governed worktree"
  prepareGovernedClone origin work

  RW.putStrLn "[2/12] clear stale promotion worktrees"
  git_ work ["worktree", "prune", "--expire", "now"]
  clearPromotionWorktree work promotion

  RW.putStrLn "[3/12] reset worktree to promoted main"
  resetToMain work

  RW.putStrLn "[4/12] ensure gadget integration branch"
  hasIntegration <- refExists work ("origin/" ++ gadgetBranch)
  unless hasIntegration $ do
    git_ work ["push", "origin", "origin/main:refs/heads/" ++ gadgetBranch]
    git_ work ["fetch", "-q", "--prune", "origin"]

  RW.putStrLn "[5/12] merge current main into gadget integration branch"
  git_ work ["checkout", "-q", "-B", tmpBranch, "origin/" ++ gadgetBranch]
  merged <- gitMaybe work ["merge", "--no-edit", "origin/main"]
  case merged of
    Nothing -> do
      _ <- gitMaybe work ["merge", "--abort"]
      fail ("unable to merge origin/main into " ++ gadgetBranch)
    Just _ -> pure ()
  git_ work ["push", "-q", "origin", "HEAD:refs/heads/" ++ gadgetBranch]
  git_ work ["checkout", "-q", "-B", "main", "origin/main"]
  git_ work ["fetch", "-q", "--prune", "origin"]

  withCurrentDirectory work $ do
    RW.putStrLn "[6/12] ensure agent lane"
    ensureAgentLane gizmo gadget agent

    -- Accepting is tolerated to fail, because the first landing on a gadget has
    -- no epoch open yet. It is not tolerated to fail *silently*: a lane that is
    -- genuinely out of sync is refused two steps later by the land itself, and
    -- swallowing the reason here turns a clear "sync the lane" into a confusing
    -- refusal with no cause attached.
    RW.putStrLn "[7/12] accept current epoch"
    gadgetAcceptEpoch gizmo gadget agent
      `catch` \problem ->
        RW.putStrLn ("  accept epoch skipped: " ++ show (problem :: SomeException))

    RW.putStrLn "[8/12] land JSON patch"
    gadgetLandJsonFile gizmo gadget agent patch

    -- Amalgamate every lane, not just the one that landed.
    --
    -- Restricting this to the landing agent meant a lane only reached
    -- integration when its own owner next landed: with two lanes running, each
    -- landing promoted a main that silently omitted the other's outstanding
    -- work. Omitting --agents makes parseAgents fall back to the whole roster,
    -- and lanes that do not exist are skipped, so whoever lands last reconciles
    -- everyone.
    RW.putStrLn "[9/12] amalgamate all lanes"
    amalgamateCli
      [ "--gadget", gizmo, gadget,
        "--verify-command", "git diff --check",
        "--apply"
      ]

  RW.putStrLn "[10/12] clear stale promotion worktree again"
  clearPromotionWorktree work promotion

  RW.putStrLn "[11/12] promote"
  withCurrentDirectory work (gadgetPromote gizmo gadget)

  RW.putStrLn "[12/12] refresh and synchronize promoted gizmo"
  resetToMain work
  refreshGizmoDirectory (work </> gizmoDir) (active </> gizmoDir)
  refreshPatchDeletions active gizmoDir patch

  -- Announce from the clone, not from the working tree.
  --
  -- Promoting has just moved origin/main, so the local branch is behind by
  -- exactly this landing. Committing the announcement there produces a push
  -- that is rejected as non-fast-forward, on a repository the user may also
  -- have work in. The clone is already sitting on the promoted head and holds
  -- nothing of the user's, so publishing from it is a fast-forward, and the
  -- bookkeeping refresh below brings the message back into the working tree.
  announceLanding work agent gizmo gadget patch
  refreshGovernedBookkeeping work active

  RW.putStrLn ("landed, promoted, and synchronized: " ++ gizmo ++ "/" ++ gadget ++ " agent " ++ agent)

-- | Land a JSON patch onto one agent lane, then fast-forward main to it.
--
-- The ordinary path for a collection with a single implementing agent. It skips
-- the epoch and the amalgamation pass entirely, because with one lane there is
-- no second history to interleave: the lane is main plus this patch, so
-- promoting it is moving a pointer rather than replaying anything.
--
-- What it keeps is the part that protects the collection. The patch must
-- compile before main moves, and the move must be a fast-forward -- so a second
-- lane landing meanwhile is detected and referred to amalgamation instead of
-- one history being forced over the other.
--
-- Amalgamation therefore becomes an explicit act, for when several agents are
-- contributing and their queues genuinely have to be reconciled.
gadgetCrash :: FilePath -> String -> String -> String -> FilePath -> String -> IO ()
gadgetCrash active gizmo gadget agent patch profile = do
  normalizeBeforeCrash active gizmo gadget agent patch
  QueueSupervisor.withTargetLock active gizmo gadget (gadgetCrashUnlocked active gizmo gadget agent patch profile)

-- | Repair collection state only when the ordinary crash guard needs it.
--
-- A clean tree is the common browser-patch case. Running queueQuiesce there
-- walks every lane and scratchpad before a gadget-local compile, even though
-- the same guard at [0/6] immediately proves that no repair is needed. Probe
-- with that exact guard first and keep quiesce as the recovery path. The guard
-- still runs again under the target lock, so this shortcut weakens no safety
-- boundary and a concurrent change cannot slip through.
--
-- Repair remains outside the target lock because quiesce may acquire other
-- gadget locks while it captures and promotes outstanding work.
normalizeBeforeCrash :: FilePath -> String -> String -> String -> FilePath -> IO ()
normalizeBeforeCrash active gizmo gadget agent patch = do
  RW.putStrLn "[preflight] checking whether collection repair is needed"
  hFlush stdout
  guarded <-
    try
      ( withCurrentDirectory active $
          worktreeGuardCli
            [ "--patch", patch,
              "--gizmo", gizmo,
              "--gadget", gadget,
              "--agent", agent
            ]
      ) :: IO (Either SomeException ())
  case guarded of
    Right () -> RW.putStrLn "[preflight] guard clear; collection sweep skipped"
    Left blocked -> do
      RW.putStrLn ("[preflight] guard requested collection repair: " ++ show blocked)
      outcome <- try (withCurrentDirectory active queueQuiesce) :: IO (Either SomeException ())
      case outcome of
        Right () -> RW.putStrLn "[preflight] collection repaired"
        Left problem -> do
          RW.putStrLn ("[preflight] quiesce did not settle everything: " ++ show problem)
          RW.putStrLn "[preflight] continuing; the guard under the target lock decides safety"
  hFlush stdout

-- | Bring an existing lane onto current promoted main before anything is
-- applied to it.
--
-- Preserving whatever head the lane happened to hold was passive to the point
-- of being a trap: a lane cut from an older main stays behind it, the patch is
-- applied and compiled on that stale base, and [6/6] then refuses the
-- fast-forward it was always going to refuse. The work is preserved, but the
-- landing has already spent a full verification build to arrive at a candidate
-- it cannot promote, and the person is told to go and amalgamate.
--
-- Reconciling here means promotion is a fast-forward by construction rather
-- than by luck. Three cases, distinguished by patch identity rather than by
-- commit identity so that work already carried to main by some other route
-- does not read as unique:
--
--   * nothing absent from main -- the lane is equal to or behind main, and
--     holds nothing of its own. Reset it to main.
--   * commits absent from main -- unpromoted work of this agent's. Replay it
--     onto main so it survives, and the incoming patch stacks on top of it.
--   * already based on main -- nothing to do.
--
-- The replay reuses the machinery quiesce promotes with, so a commit whose
-- content main already carries is skipped rather than treated as a conflict.
reconcileLaneWithMain :: FilePath -> String -> IO ()
reconcileLaneWithMain work laneBranch = do
  git_ work ["fetch", "-q", "--prune", "origin"]
  let laneRef = "origin/" ++ laneBranch
  laneCommit <- commitOf work laneRef
  promoted <- commitOf work mainRef
  if laneCommit == promoted
    then RW.putStrLn "  lane is already at promoted main"
    else do
      absent <- absentPatchCommits work laneRef
      if null absent
        then do
          forceAlign work laneBranch mainRef
          RW.putStrLn "  lane held nothing main lacks; reset to promoted main"
        else do
          basedOnMain <- refDescendsFrom work promoted laneRef
          if basedOnMain
            then
              RW.putStrLn
                ( "  lane carries "
                    ++ show (length absent)
                    ++ " unpromoted commit(s) and is already based on main"
                )
            else do
              RW.putStrLn
                ( "  lane carries "
                    ++ show (length absent)
                    ++ " unpromoted commit(s) from an older main; replaying onto promoted main"
                )
              replayLaneOntoMain work laneBranch absent
  git_ work ["fetch", "-q", "--prune", "origin"]

-- | Rebuild the lane as promoted main plus its own unpromoted commits.
--
-- Done in a scratch worktree and force-pushed with a lease, so a lane that
-- moved under us aborts rather than being overwritten.
replayLaneOntoMain :: FilePath -> String -> [String] -> IO ()
replayLaneOntoMain work laneBranch absent = do
  expectedLane <- commitOf work ("origin/" ++ laneBranch)
  w <- worktree work ("crash-lane" </> takeFileName laneBranch) mainRef
  let finish = removeWorktree work w
  ( do
      forM_ absent (cherryPickAdvancing w)
      git_
        w
        [ "push",
          "-q",
          "--force-with-lease=" ++ laneBranch ++ ":" ++ expectedLane,
          "origin",
          "HEAD:refs/heads/" ++ laneBranch
        ]
      RW.putStrLn ("  lane rebased onto promoted main (" ++ show (length absent) ++ " commit(s) replayed)")
    )
    `finally` finish

gadgetCrashUnlocked :: FilePath -> String -> String -> String -> FilePath -> String -> IO ()
gadgetCrashUnlocked active gizmo gadget agent patch profile = do
  let origin = governedOrigin active
      gadgetBranch = integrationBranch gizmo gadget
      laneBranch = gadgetAgentBranch gizmo gadget agent
      gizmoDir = gizmo ++ ".gizmo"
      agentName = cleanName agent
  -- Beside the collection rather than in %TEMP%. The clone is the expensive
  -- part of a crash -- a full copy of the governed repository -- and %TEMP% is
  -- swept, so every sweep silently turned the next landing back into a cold
  -- clone. Under .forks it persists and 'prepareGovernedClone' only fetches.
  let work = active </> forksDir </> ("crash-" ++ agentName)
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  requireGovernedInputs patch origin
  RW.putStrLn ("crashing " ++ gizmo ++ "/" ++ gadget ++ " onto lane " ++ laneBranch ++ " profile " ++ profile)
  hFlush stdout
  RW.putStrLn "this does not amalgamate or promote"
  RW.putStrLn "nothing is committed or pushed until the applied patch has compiled locally"

  RW.putStrLn "[0/6] guard unlanded work"
  withCurrentDirectory active $
    worktreeGuardCli
      [ "--patch", patch,
        "--gizmo", gizmo,
        "--gadget", gadget,
        "--agent", agent
      ]

  RW.putStrLn "[1/6] prepare local repository"
  prepareGovernedClone origin work

  RW.putStrLn "[2/6] reconcile the lane with promoted main"
  laneExists <- refExists work ("origin/" ++ laneBranch)
  if laneExists
    then reconcileLaneWithMain work laneBranch
    else do
      hasIntegration <- refExists work ("origin/" ++ gadgetBranch)
      unless hasIntegration $
        fail ("gadget integration branch not found: " ++ gadgetBranch)
      git_ work ["push", "-q", "origin", "origin/" ++ gadgetBranch ++ ":refs/heads/" ++ laneBranch]
      git_ work ["fetch", "-q", "--prune", "origin"]

  RW.putStrLn "[3/6] materialize lane head (patch not applied yet)"
  git_ work ["fetch", "-q", "--prune", "origin"]
  git_ work ["checkout", "-q", "-B", "crash-local", "origin/" ++ laneBranch]
  git_ work ["reset", "-q", "--hard", "origin/" ++ laneBranch]
  git_ work ["clean", "-q", "-fd"]

  -- Apply and compile before touching git at all. A crash landing used to
  -- commit and push the patch to the lane first and only find out afterward
  -- whether it compiled, so every rejected patch was already a pushed commit
  -- -- one that a later catch had to notice and force-align away. That reset
  -- ran after the fact, in its own step, with its own window where a
  -- concurrent queue-quiesce (or, as happened here, a person's own git
  -- commands sharing this same local origin) could observe the lane mid-way
  -- and either fail on it or race the reset outright. Applying and verifying
  -- on disk first and only running git afterward, once, removes the pushed
  -- commit that ever needed undoing rather than getting faster at undoing it.
  RW.putStrLn "[4/6] apply the patch and verify it compiles (no git mutation yet)"
  payload <- parseJsonFile patch
  case stringMaybe "agent" payload of
    Just payloadAgent
      | cleanName payloadAgent /= agentName ->
          fail
            ( "land agent "
                ++ show agentName
                ++ " does not match payload agent "
                ++ show payloadAgent
                ++ "; agents must land on their named lane"
            )
    _ -> pure ()
  applyPayload work payload
  appendLedger
    work
    ("forks/replay-ledger/gadgets/" ++ gizmo ++ "/" ++ gadget ++ "/" ++ agentName ++ ".json")
    agentName
    payload
    laneBranch
  touched <- patchPaths patch
  packages <- packagesTouchedBy active touched
  if null packages
    then RW.putStrLn "  no package sources touched; nothing to compile"
    else do
      RW.putStrLn ("  compiling " ++ unwords packages)
      runShell work (gadgetVerifyCommand active gizmo gadget packages)
  -- A thrown exception above leaves this function here: nothing has been
  -- staged, committed, or pushed, so there is nothing to undo. The worktree
  -- is discarded (or reused and reset by [1/6]/[3/6]) on the next attempt.

  RW.putStrLn "[5/6] commit and push the verified patch to the lane"
  git_ work ["add", "-A"]
  changed <- git work ["diff", "--cached", "--name-status"]
  when (null changed) (fail "JSON patch produced no file changes")
  git_ work ["-c", "user.name=Forks", "-c", "user.email=forks@local", "commit", "-q", "-m", "Import " ++ agentName ++ " JSON submission"]
  git_ work ["push", "-q", "origin", "HEAD:refs/heads/" ++ laneBranch]
  git_ work ["fetch", "-q", "--prune", "origin"]

  -- Promotion, when one lane is the whole story.
  --
  -- With a single implementing agent there is nothing to reconcile: the lane
  -- already contains main plus this patch, so promoting is moving a pointer.
  -- Amalgamation exists to interleave several lanes, and running it for one
  -- costs the entire stacking pass -- a worktree, an epoch, a renewal per pad
  -- -- to arrive at the commit the lane was already sitting on.
  --
  -- Strictly a fast-forward. If main has moved underneath, that means another
  -- lane landed while this one was open, which is precisely the case
  -- amalgamation is for; refusing here says so rather than forcing one lane's
  -- history over the other's.
  --
  -- The commit-and-push above and this fast-forward are the only git mutation
  -- left in a crash landing, and both run only after the patch already
  -- compiled. A catch remains here rather than around the whole function: if
  -- a push races or fails for a reason outside this patch's own correctness
  -- (this shared local origin under concurrent use, an interrupted process),
  -- the lane is force-aligned back to the current target rather than left
  -- holding a commit that will never promote. "Main has advanced past this
  -- lane" is not that case -- it does not throw, so it never reaches the
  -- catch, and the lane keeps its (now-verified) content for amalgamation to
  -- reconcile instead of losing it to a reset that assumed it was garbage.
  promoted <-
    ( do
        RW.putStrLn "[6/6] fast-forward main to the lane"
        mainCommit <- commitOf work mainRef
        ahead <- refDescendsFrom work mainCommit ("origin/" ++ laneBranch)
        if not ahead
          then do
            RW.putStrLn "  main has advanced past this lane; not promoting"
            RW.putStrLn "  another lane landed meanwhile: amalgamate to reconcile them"
            pure False
          else do
            git_ work ["push", "-q", "origin", "origin/" ++ laneBranch ++ ":refs/heads/main"]
            -- The integration ref moves with main, or quiesce reads the lane as
            -- carrying unpromoted commits and tries to promote it all over again.
            git_ work ["push", "-q", "origin", "origin/" ++ laneBranch ++ ":refs/heads/" ++ gadgetBranch]
            RW.putStrLn ("  promoted " ++ gizmo ++ "/" ++ gadget)
            pure True
    )
      `catch` \(problem :: SomeException) -> do
        RW.putStrLn "  push failed after a verified patch; resetting lane to current target so the failed attempt does not linger"
        forceAlign active laneBranch (targetRef gizmo gadget)
        throwIO problem

  if promoted
    then do
      RW.putStrLn "[7/7] refresh active gizmo from promoted lane"
      refreshGizmoDirectory (work </> gizmoDir) (active </> gizmoDir)
      RW.putStrLn ("crashed and synchronized from lane: " ++ laneBranch)
    else
      fail "main advanced past this verified lane; patch preserved on lane for amalgamation"


resetToMain :: FilePath -> IO ()
resetToMain work = do
  git_ work ["fetch", "-q", "--prune", "origin"]
  git_ work ["checkout", "-q", "-B", "main", "origin/main"]
  git_ work ["reset", "-q", "--hard", "origin/main"]
  git_ work ["clean", "-q", "-fd"]

stampPromotion :: FilePath -> String -> String -> IO ()
stampPromotion w gizmo gadget = do
  now <- nowIso
  let indexPath = w </> "docs" </> "forks" </> "main-history" </> "index.json"
  createDirectoryIfMissing True (takeDirectory indexPath)
  old <- doesFileExist indexPath >>= \case
    False -> pure (JObject M.empty)
    True -> parseJsonFile indexPath
  let entries = case lookupKey "entries" old of
        Just (JArray xs) -> xs
        _ -> []
      entry =
        obj
          [ ("kind", JString "gadget_promotion"),
            ("gizmo", JString gizmo),
            ("gadget", JString gadget),
            ("created_at", JString now)
          ]
      newIndex = obj [("format", JString "LS_MAIN_HISTORY_INDEX_V1"), ("entries", JArray (entries ++ [entry]))]
  RW.writeFileTextAs indexPath (encodeJsonPretty newIndex ++ "\n")
  git_ w ["add", "-A"]
  diff <- git w ["diff", "--cached", "--name-status"]
  unless (null diff) $
    git_ w ["-c", "user.name=Forks", "-c", "user.email=forks@local", "commit", "-q", "-m", "Promote " ++ gizmo ++ "/" ++ gadget]

-- Replay plan

-- | What in the working tree is not yet landed.
--
-- Answering this by hand is unreliable: the local branch drifts behind the
-- promoted ref, and every git comparison then inherits a stale index and
-- reports files as missing that are present on disk. This syncs the local
-- branch to the promoted ref first, so the comparison is against what is
-- actually landed rather than against whatever the branch last saw.
--
-- Build state and Forks bookkeeping are excluded. Neither is drift: build
-- output is regenerated, and forks/ and docs/forks/ live in the repository but
-- are never materialised into the working tree, because landing copies gizmo
-- directories rather than the collection root.
-- | Open an agent's scratchpad: a persistent worktree checked out on that
-- agent's lane.
--
-- The lane worktree is the scratchpad. Work belongs here rather than in the
-- live collection tree, because a landing copies gizmo directories over the
-- live tree and will overwrite anything sitting there un-landed. Work done in a
-- scratchpad is on a branch, so when amalgamation moves the accepted target
-- underneath it the diff is captured and replayed rather than lost.
--
-- An existing scratchpad is refused, never reused or recreated. Recreating
-- would destroy work; reuse would let two processes edit and submit one lane.
scratchpadOpen :: String -> String -> String -> IO ()
scratchpadOpen gizmo gadget agent = do
  root <- getCurrentDirectory
  fetchOrigin root
  integrationExists <- refExists root (targetRef gizmo gadget)
  unless integrationExists $ do
    forceAlign root (integrationBranch gizmo gadget) mainRef
    fetchOrigin root
    RW.putStrLn ("scratchpad: initialized " ++ gizmo ++ "/" ++ gadget ++ " integration from promoted main")
  -- A scratchpad is useful only when its accepted base is current.  Gadget
  -- integrations legitimately lag main after another gadget is promoted; align
  -- that stale ancestor before selecting the lane.  An integration ahead of or
  -- diverged from main is pending work and is refused by this same predicate.
  _ <- requireMainAtLatestAmalgamation root gizmo gadget
  path <- activeScratchpadPath root gizmo gadget agent
  let lane = gadgetAgentBranch gizmo gadget agent
      laneRef = "origin/" ++ lane
  laneExists <- refExists root laneRef
  unless laneExists $ forceAlign root lane (targetRef gizmo gadget)
  exists <- doesDirectoryExist path
  if exists
    then refuseExistingScratchpad gizmo gadget agent path
    else do
      createDirectoryIfMissing True (takeDirectory path)
      -- Detached, deliberately. Amalgamation resets the lane after extracting
      -- its diff, and git refuses to force update a branch that a worktree has
      -- checked out. Holding the branch here would make the scratchpad block
      -- the very mechanism it exists to survive.
      -- Start from the accepted line whenever the lane has fallen behind it.
      -- A replay is everything beyond the scratchpad's merge base with the
      -- target, so a stale base silently widens it to include every change made
      -- since the lane was last aligned -- which is how a five-file edit became
      -- a patch carrying an unrelated binary and failed to apply at submission.
      -- Nothing is discarded here: commits already on the lane stay on the lane
      -- ref, which is named so they can be recovered deliberately.
      targetCommit <- trimWhitespace <$> git root ["rev-parse", targetRef gizmo gadget]
      current <- refDescendsFrom root targetCommit laneRef
      startPoint <-
        if current
          then pure laneRef
          else do
            RW.putStrLn ("scratchpad: lane is behind " ++ targetRef gizmo gadget ++ "; starting from the accepted line")
            RW.putStrLn ("  anything already committed on " ++ laneRef ++ " remains there")
            pure (targetRef gizmo gadget)
      -- Clear any registration left for this path before claiming it. A pad
      -- directory can be removed while git still holds an administrative entry
      -- for it -- by a cleanup, a failed run, or a hand-deleted pad -- and the
      -- add then refuses with "missing but already registered", which no
      -- amount of retrying resolves and which blocks the gadget outright.
      git_ root ["worktree", "prune"]
      git_ root ["worktree", "add", "-q", "--detach", path, startPoint]
      -- Record what this scratchpad was based on. A replay is the agent's own
      -- work, and the only reliable way to say what that is, is to remember
      -- where they started. Deriving it later from a merge base fails the
      -- moment the target moves underneath -- integration is force-aligned to
      -- main at submission, so a scratchpad opened while the gadget was behind
      -- would otherwise produce a replay spanning that entire jump.
      startCommit <- trimWhitespace <$> git root ["rev-parse", startPoint]
      recordScratchpadBase root gizmo gadget agent startCommit
      RW.putStrLn ("scratchpad: created " ++ path)
  RW.putStrLn ("  lane:  " ++ lane)
  RW.putStrLn ("  edit here, commit, then amalgamate; do not edit the live tree")

-- LLAMBDA-DESIGN:GOV-SCRATCHPAD-EXCLUSIVE
refuseExistingScratchpad :: String -> String -> String -> FilePath -> IO ()
refuseExistingScratchpad gizmo gadget agent path =
  fail
    ( "scratchpad already open for "
        ++ gizmo
        ++ "/"
        ++ gadget
        ++ "/"
        ++ agent
        ++ ": "
        ++ path
        ++ "\n  inspect it with scratchpad-list, renew it with scratchpad-renew, or use a distinct agent"
    )

cogScratchpadExclusive :: IO String
cogScratchpadExclusive = do
  temp <- getTemporaryDirectory
  let path = temp </> "operations-hs-exclusive-scratchpad-cog"
      marker = path </> "agent-work.txt"
  safeRemoveDir path
  createDirectoryIfMissing True path
  RW.writeFileTextAs marker "first process bytes\n"
  second <- try (refuseExistingScratchpad "sbx" "core" "ed" path) :: IO (Either SomeException ())
  after <- RW.readFileStrict marker
  safeRemoveDir path
  pure $
    if either (const True) (const False) second && after == "first process bytes\n"
      then "cog-scratchpad-exclusive: ok"
      else "cog-scratchpad-exclusive: failed"

-- | Place an agent's replay on top of the newly amalgamated lane.
--
-- Amalgamation resets the lane to the accepted target, so a scratchpad opened
-- before it is now sitting on a base that no longer exists. Renewal takes
-- whatever the agent has that is not yet on the lane -- their replay -- moves
-- the scratchpad onto the new lane, and lands the replay back on top.
--
-- Landing on top is deliberately naive: no diff between the old and new main is
-- computed, because in the common case the replay applies to the new lane
-- exactly as it applied to the old one, and computing the difference would be
-- work done for nothing. When the naive attempt does not apply, that is where
-- automation stops. The replay is preserved as a patch and it becomes the
-- agent's task to reconcile it, which is a judgement no tool should make.
scratchpadRenew :: String -> String -> String -> IO ()
scratchpadRenew gizmo gadget agent =
  renewScratchpadOnto gizmo gadget agent ("origin/" ++ gadgetAgentBranch gizmo gadget agent)

-- | Replay a scratchpad's work on top of a given accepted ref.
--
-- Renewal is not only an after-submission step. A scratchpad left open while
-- main moves sits on a base the open epoch no longer accepts, and its
-- submission is refused before it starts. Landing the replay on the fresh
-- target is that same operation aimed at a different ref, so it is one
-- function rather than two that drift apart.
renewScratchpadOnto :: String -> String -> String -> String -> IO ()
renewScratchpadOnto gizmo gadget agent laneRef = do
  root <- getCurrentDirectory
  path <- activeScratchpadPath root gizmo gadget agent
  present <- doesDirectoryExist path
  unless present (fail ("no scratchpad open for " ++ gizmo ++ "/" ++ gadget ++ "/" ++ agent ++ ": " ++ path))
  fetchOrigin root
  targetCommit <- commitOf root laneRef
  cleanAncestor <- scratchpadIsCleanAncestor path targetCommit
  if cleanAncestor
    then do
      git_ path ["checkout", "-q", "--detach", "-f", targetCommit]
      recordScratchpadBase root gizmo gadget agent targetCommit
      RW.putStrLn "scratchpad-renew: clean accepted ancestor aligned directly; no replay reconstruction required"
    else renewScratchpadReplay root path gizmo gadget agent targetCommit

-- | A clean scratchpad whose HEAD is already contained by the accepted target
-- has no novel content to replay. This includes a stale checkout whose recorded
-- base has moved ahead of HEAD: treating the reverse historical gap as agent
-- work manufactures a large regressive patch and can make an unrelated landing
-- spend minutes proving content that is already accepted.
scratchpadIsCleanAncestor :: FilePath -> String -> IO Bool
scratchpadIsCleanAncestor path targetCommit = do
  status <- git path ["status", "--porcelain=v1", "--untracked-files=all"]
  headCommit <- trimWhitespace <$> git path ["rev-parse", "HEAD"]
  contained <- gitMaybe path ["merge-base", "--is-ancestor", headCommit, targetCommit]
  pure (null (trimWhitespace status) && isJust contained)

renewScratchpadReplay :: FilePath -> FilePath -> String -> String -> String -> String -> IO ()
renewScratchpadReplay root path gizmo gadget agent targetCommit = do
  -- The replay is everything the scratchpad holds beyond the point at which it
  -- last agreed with the accepted line.
  recorded <- readScratchpadBase root gizmo gadget agent
  base <- case recorded of
    Just commit -> pure commit
    -- Scratchpads opened before bases were recorded still have to renew, and a
    -- merge base is the best available guess for them.
    Nothing -> trimWhitespace <$> git path ["merge-base", "HEAD", targetRef gizmo gadget]
  git_ path ["add", "-A"]
  -- Preserve the replay as its actual ordered patches. Commits are stable
  -- checkpoints; the staged/working diff is the current top entry.
  replayEntries <- captureReplayQueue path base
  let replay = concatMap ReplayQueue.entryPatch replayEntries
  underlay <- normalizeLf <$> gitRaw root ["diff", "--binary", base, targetCommit]
  unless (null (trimWhitespace underlay)) $
    saveScratchpadUnderlay root gizmo gadget agent base targetCommit underlay
  queuePath <- ReplayQueue.writeSnapshot root gizmo gadget agent base targetCommit underlay replayEntries
  RW.putStrLn ("scratchpad-renew: replay queue snapshot " ++ queuePath)
  if null replayEntries
    then do
      git_ path ["checkout", "-q", "--detach", "-f", targetCommit]
      recordScratchpadBase root gizmo gadget agent targetCommit
      RW.putStrLn ("scratchpad-renew: accepted underlay installed; no current replay to restack")
    else do
      -- Save the current replay before testing the new underlay. On conflict
      -- the real pad remains present as the primary copy and this patch is the
      -- portable reconciliation copy.
      saveScratchpadReplay root gizmo gadget agent replay
      -- Prove the stack away from the real pad. A failed apply must not replace
      -- the agent's working copy with the new lane; both layers remain
      -- available for reconciliation in place and as saved patch artefacts.
      git_ root ["worktree", "prune"]
      check <- worktree root ("scratchpad-stacks" </> gizmo ++ "-" ++ gadget ++ "-" ++ agent) targetCommit
      conflict <- applyReplayQueue check replayEntries
      if isNothing conflict
        then do
          removeWorktree root check
          git_ path ["checkout", "-q", "--detach", "-f", targetCommit]
          git_ path ["clean", "-qfd"]
          realConflict <- applyReplayQueue path replayEntries
          unless (isNothing realConflict) (fail "scratchpad-renew: proven replay queue unexpectedly failed in the real scratchpad")
          recordScratchpadBase root gizmo gadget agent targetCommit
          RW.putStrLn ("scratchpad-renew: accepted underlay installed beneath " ++ show (length replayEntries) ++ " replay patch(es)")
        else do
          removeWorktree root check
          RW.putStrLn ("scratchpad-renew: accepted underlay could not support replay entry " ++ fromMaybe "unknown" conflict)
          RW.putStrLn ("  scratchpad content retained: " ++ path)
          RW.putStrLn ("  replay queue: " ++ queuePath)
          RW.putStrLn ("  current replay: " ++ scratchpadReplayPath root gizmo gadget agent)
          RW.putStrLn ("  accepted underlay: " ++ scratchpadUnderlayPatchPath root gizmo gadget agent targetCommit)
          fail "scratchpad-renew: manual queue reconciliation required; current work remains in place"

-- LLAMBDA-DESIGN:GOV-REPLAY-QUEUE-CALLSIGN
captureReplayQueue :: FilePath -> String -> IO [ReplayQueue.Entry]
captureReplayQueue path base = do
  headCommit <- trimWhitespace <$> git path ["rev-parse", "HEAD"]
  ancestor <- gitMaybe path ["merge-base", "--is-ancestor", base, headCommit]
  if isNothing ancestor
    then do
      aggregate <- normalizeLf <$> gitRaw path ["diff", "--binary", base]
      pure [ReplayQueue.Entry "legacy-aggregate" aggregate | not (null (trimWhitespace aggregate))]
    else do
      commits <- lines <$> git path ["rev-list", "--reverse", base ++ ".." ++ headCommit]
      committed <- forM commits $ \commit -> do
        parent <- trimWhitespace <$> git path ["rev-parse", commit ++ "^"]
        patch <- normalizeLf <$> gitRaw path ["diff", "--binary", parent, commit]
        pure (ReplayQueue.Entry ("commit-" ++ take 12 commit) patch)
      current <- normalizeLf <$> gitRaw path ["diff", "--binary", "HEAD"]
      pure (committed ++ [ReplayQueue.Entry "current-working" current | not (null (trimWhitespace current))])

applyReplayQueue :: FilePath -> [ReplayQueue.Entry] -> IO (Maybe String)
applyReplayQueue _ [] = pure Nothing
applyReplayQueue path (entry : rest) = do
  let patch = ReplayQueue.entryPatch entry
  canApply <- gitApplyWith ["apply", "--check", "--ignore-whitespace", "--3way", "--binary", "-"] path patch
  if canApply
    then do
      applied <- tryGitApply path patch
      if applied then applyReplayQueue path rest else pure (Just (ReplayQueue.entryLabel entry))
    else do
      contained <- gitApplyWith ["apply", "--check", "--reverse", "--ignore-whitespace", "--binary", "-"] path patch
      if contained then applyReplayQueue path rest else pure (Just (ReplayQueue.entryLabel entry))

-- | Where a scratchpad's base commit is remembered.
scratchpadBasePath :: FilePath -> String -> String -> String -> FilePath
scratchpadBasePath root gizmo gadget agent =
  root </> forksDir </> "scratchpad-bases" </> (gizmo ++ "_" ++ gadget ++ "_" ++ agent ++ ".base")

recordScratchpadBase :: FilePath -> String -> String -> String -> String -> IO ()
recordScratchpadBase root gizmo gadget agent commit = do
  let target = scratchpadBasePath root gizmo gadget agent
  createDirectoryIfMissing True (takeDirectory target)
  RW.writeFileTextAs target (commit ++ "\n")

readScratchpadBase :: FilePath -> String -> String -> String -> IO (Maybe String)
readScratchpadBase root gizmo gadget agent = do
  let source = scratchpadBasePath root gizmo gadget agent
  present <- doesFileExist source
  if not present
    then pure Nothing
    else do
      text <- RW.readFileStrict source
      length text `seq` pure (let value = trimWhitespace text in if null value then Nothing else Just value)

scratchpadReplayPath :: FilePath -> String -> String -> String -> FilePath
scratchpadReplayPath root gizmo gadget agent =
  root </> forksDir </> "scratchpad-replays" </> (gizmo ++ "_" ++ gadget ++ "_" ++ agent ++ ".patch")

saveScratchpadReplay :: FilePath -> String -> String -> String -> String -> IO ()
saveScratchpadReplay root gizmo gadget agent replay = do
  let target = scratchpadReplayPath root gizmo gadget agent
  createDirectoryIfMissing True (takeDirectory target)
  -- Binary-preserving path: always go through ReadWriteAndType (writeFileTextAs /
  -- writeFileBytes), never Prelude text I/O. On Windows platform text mode rewrites every
  -- LF in the patch as CRLF, which git then rejects as corrupt. This file is
  -- written only when a replay has failed to land, so it is the sole surviving
  -- record of that work at precisely the moment it is unrecoverable elsewhere:
  -- a preserved patch that cannot be applied preserves nothing.
  RW.writeFileTextAs target replay

scratchpadUnderlayDir :: FilePath -> String -> String -> String -> FilePath
scratchpadUnderlayDir root gizmo gadget agent =
  root </> forksDir </> "scratchpad-underlays" </> (cleanName gizmo ++ "_" ++ cleanName gadget ++ "_" ++ cleanName agent)

scratchpadUnderlayPatchPath :: FilePath -> String -> String -> String -> String -> FilePath
scratchpadUnderlayPatchPath root gizmo gadget agent targetCommit =
  scratchpadUnderlayDir root gizmo gadget agent </> targetCommit ++ ".patch"

saveScratchpadUnderlay :: FilePath -> String -> String -> String -> String -> String -> String -> IO ()
saveScratchpadUnderlay root gizmo gadget agent base targetCommit patch = do
  let dir = scratchpadUnderlayDir root gizmo gadget agent
      patchPath = scratchpadUnderlayPatchPath root gizmo gadget agent targetCommit
      receiptPath = dir </> targetCommit ++ ".txt"
  createDirectoryIfMissing True dir
  RW.writeRaw patchPath patch
  RW.writeFileTextAs receiptPath ("base=" ++ base ++ "\ntarget=" ++ targetCommit ++ "\n")

-- | Turn the current top of a replay into another durable queue entry without
-- submitting it. The lane is pushed so the queue can be recovered elsewhere,
-- while Callsign advertises only its ordering state on the independent channel.
scratchpadEnqueue :: String -> String -> String -> [String] -> IO ()
scratchpadEnqueue gizmo gadget agent argv = do
  root <- getCurrentDirectory
  path <- activeScratchpadPath root gizmo gadget agent
  base <- requireScratchpadBase root gizmo gadget agent
  git_ path ["add", "-A"]
  staged <- git path ["diff", "--cached", "--name-status"]
  unless (null (trimWhitespace staged)) $
    git_ path
      [ "-c", "user.name=Forks", "-c", "user.email=forks@local",
        "commit", "-q", "-m", fromMaybe ("Replay queue entry from " ++ agent) (option "--message" argv)
      ]
  git_ path ["push", "-q", "-f", "origin", "HEAD:refs/heads/" ++ gadgetAgentBranch gizmo gadget agent]
  (_, target, entries, queuePath) <- snapshotCurrentQueue root path gizmo gadget agent base
  when (null entries) (fail "scratchpad-enqueue: no replay to queue")
  QueueSupervisor.writeJob
    root
    QueueSupervisor.Job
      { QueueSupervisor.jobGizmo = gizmo,
        QueueSupervisor.jobGadget = gadget,
        QueueSupervisor.jobAgent = agent,
        QueueSupervisor.jobBase = base,
        QueueSupervisor.jobTarget = target,
        QueueSupervisor.jobDepth = length entries,
        QueueSupervisor.jobLastFailure = Nothing
      }
  publishReplayQueue root gizmo gadget agent "waiting" base entries
  RW.putStrLn ("scratchpad-enqueue: depth=" ++ show (length entries) ++ " target=" ++ target)
  RW.putStrLn ("  replay queue: " ++ queuePath)
  if "--defer" `elem` argv
    then RW.putStrLn "scratchpad-enqueue: deferred; run scratchpad-supervise to advance the queue"
    else do
      supervised <- QueueSupervisor.tryWithTargetLock root gizmo gadget (supervisePendingQueues root gizmo gadget)
      when (isNothing supervised) $
        RW.putStrLn "scratchpad-enqueue: supervisor already active; durable job left for its next scan"

scratchpadQueue :: String -> String -> String -> IO ()
scratchpadQueue gizmo gadget agent = do
  root <- getCurrentDirectory
  path <- activeScratchpadPath root gizmo gadget agent
  base <- requireScratchpadBase root gizmo gadget agent
  git_ path ["add", "-A"]
  (_, target, entries, queuePath) <- snapshotCurrentQueue root path gizmo gadget agent base
  publishReplayQueue root gizmo gadget agent "waiting" base entries
  RW.putStrLn ("scratchpad-queue: depth=" ++ show (length entries) ++ " foundation=" ++ base ++ " target=" ++ target)
  RW.putStrLn ("  replay queue: " ++ queuePath)

requireScratchpadBase :: FilePath -> String -> String -> String -> IO String
requireScratchpadBase root gizmo gadget agent =
  readScratchpadBase root gizmo gadget agent >>= \case
    Just base -> pure base
    Nothing -> fail ("scratchpad replay queue has no recorded foundation for " ++ gizmo ++ "/" ++ gadget ++ "/" ++ agent)

snapshotCurrentQueue :: FilePath -> FilePath -> String -> String -> String -> String -> IO (String, String, [ReplayQueue.Entry], FilePath)
snapshotCurrentQueue root path gizmo gadget agent base = do
  fetchOrigin root
  target <- commitOf root (targetRef gizmo gadget)
  entries <- captureReplayQueue path base
  underlay <- normalizeLf <$> gitRaw root ["diff", "--binary", base, target]
  queuePath <- ReplayQueue.writeSnapshot root gizmo gadget agent base target underlay entries
  pure (base, target, entries, queuePath)

publishReplayQueue :: FilePath -> String -> String -> String -> String -> String -> [ReplayQueue.Entry] -> IO ()
publishReplayQueue root gizmo gadget agent state base entries = do
  views <- Parallel.landingViews gizmo gadget agent []
  let planContext = concatMap (("\n" ++) . Parallel.queueAnnouncement) views
      body = Callsign.queueAnnouncement agent gizmo gadget state (length entries) base ++ planContext
  _ <- publishCallsignMessage root agent "replay-queue" body
  pure ()

withGadgetSubmissionLock :: String -> String -> IO a -> IO a
withGadgetSubmissionLock gizmo gadget action = do
  root <- getCurrentDirectory
  QueueSupervisor.withTargetLock root gizmo gadget action

-- | Advance every explicitly enqueued replay that is currently eligible.
--
-- Enqueue writes the durable job before trying this lock.  A concurrent
-- supervisor therefore cannot lose a late arrival: it rescans after each
-- promotion and once more before releasing the lock.  Failed jobs remain on
-- disk with their diagnostic and are not retried in a tight loop.
-- LLAMBDA-DESIGN:GOV-QUEUE-SUPERVISOR
scratchpadSupervise :: String -> String -> [String] -> IO ()
scratchpadSupervise gizmo gadget argv = do
  root <- getCurrentDirectory
  if "--clear-stale-lock" `elem` argv
    then do
      cleared <- QueueSupervisor.clearLock root gizmo gadget
      RW.putStrLn ("queue-supervisor: stale lock " ++ if cleared then "cleared" else "not present")
    else QueueSupervisor.withTargetLock root gizmo gadget (supervisePendingQueues root gizmo gadget)

supervisePendingQueues :: FilePath -> String -> String -> IO ()
supervisePendingQueues root gizmo gadget = loop []
  where
    loop attempted = do
      jobs <- QueueSupervisor.pendingJobs root gizmo gadget
      candidates <- forM [job | job <- jobs, QueueSupervisor.jobAgent job `notElem` attempted] $ \job -> do
        views <- Parallel.landingViews gizmo gadget (QueueSupervisor.jobAgent job) []
        let blockers = Parallel.submissionBlockers views
            positions = [Parallel.planQueuePosition view | view <- views, Parallel.planQueuePosition view > 0]
            priority = if null positions then maxBound else maximum positions
        pure (priority, QueueSupervisor.jobAgent job, blockers, job)
      case sortOn (\(priority, agent, _, _) -> (priority, agent)) [candidate | candidate@(_, _, blockers, _) <- candidates, null blockers] of
        [] -> do
          let waiting = [(QueueSupervisor.jobAgent job, blockers) | (_, _, blockers, job) <- candidates]
          if null jobs
            then RW.putStrLn "queue-supervisor: queue empty"
            else do
              RW.putStrLn ("queue-supervisor: " ++ show (length jobs) ++ " durable job(s) waiting")
              forM_ waiting $ \(agent, blockers) ->
                RW.putStrLn ("  " ++ agent ++ if null blockers then ": failed in this pass" else ": " ++ intercalate "; " blockers)
        (_, agent, _, job) : _ -> do
          RW.putStrLn ("queue-supervisor: submitting " ++ gizmo ++ "/" ++ gadget ++ "/" ++ agent)
          outcome <- try (scratchpadSubmitUnlocked gizmo gadget agent ["--message", "queue-supervisor: submit " ++ agent])
          case outcome of
            Right () -> do
              QueueSupervisor.removeJob root job
              RW.putStrLn ("queue-supervisor: completed " ++ agent)
              loop attempted
            Left (problem :: SomeException) -> do
              QueueSupervisor.recordFailure root job (show problem)
              _ <- try (publishCallsignMessage root agent "replay-queue-failed" (show problem)) :: IO (Either SomeException Callsign.Message)
              RW.putStrLn ("queue-supervisor: retained failed job for " ++ agent ++ ": " ++ show problem)
              loop (agent : attempted)

-- LLAMBDA-DESIGN:GOV-ATOMIC-PLAN-ACCEPTANCE
stageAcceleratorAcceptances :: FilePath -> String -> String -> String -> [Parallel.PlanView] -> IO ()
stageAcceleratorAcceptances path gizmo gadget agent views =
  withCurrentDirectory path $
    forM_ views $ \view ->
      when (Parallel.planQueuePosition view > 0) $ do
        result <-
          Accelerator.go
            "accept"
            [ gizmo,
              gadget,
              Parallel.planName view,
              agent,
              show (Parallel.planSlot view),
              "--note",
              "accepted by queue-supervised scratchpad promotion"
            ]
        unless ("wrote " `isPrefixOf` result) $
          fail ("queue-supervisor: could not stage Accelerator acceptance: " ++ result)

-- | Submit the work in an agent's scratchpad, all the way to main.
--
-- The scratchpad is a worktree on the agent's lane, so submission is: commit
-- what is there, push the lane, accept the current epoch, amalgamate and
-- promote. This deliberately does not call ensure-agent-lane, which force
-- aligns the lane to integration and would destroy the very commits being
-- submitted -- that step belongs to the JSON patch route, where the lane is
-- meant to start clean.
--
-- Amalgamation captures the lane diff and replays it against the accepted
-- target, so work survives the target moving underneath it. That is the whole
-- reason to work in a scratchpad rather than the live tree.
scratchpadSubmit :: String -> String -> String -> [String] -> IO ()
scratchpadSubmit gizmo gadget agent argv = do
  root <- getCurrentDirectory
  withGadgetSubmissionLock gizmo gadget $ do
    scratchpadSubmitUnlocked gizmo gadget agent argv
    jobs <- QueueSupervisor.pendingJobs root gizmo gadget
    mapM_ (QueueSupervisor.removeJob root) [job | job <- jobs, QueueSupervisor.jobAgent job == agent]

scratchpadSubmitUnlocked :: String -> String -> String -> [String] -> IO ()
scratchpadSubmitUnlocked gizmo gadget agent argv = do
  root <- getCurrentDirectory
  path <- activeScratchpadPath root gizmo gadget agent
  let lane = gadgetAgentBranch gizmo gadget agent
  present <- doesDirectoryExist path
  unless present (fail ("no scratchpad open for " ++ gizmo ++ "/" ++ gadget ++ "/" ++ agent ++ ": " ++ path))
  planViews <- Parallel.landingViews gizmo gadget agent []
  let blockers = Parallel.submissionBlockers planViews
  unless (null blockers) $
    fail
      ( "scratchpad-submit: Accelerator replay queue is not ready:\n  "
          ++ intercalate "\n  " blockers
      )
  -- A pending amalgamation must be promoted before another scratchpad can be
  -- replayed. Rewinding integration to main here would silently discard the
  -- evidence that main is behind; only a stale integration ref may be moved
  -- forward to main.
  expectedMain <- requireMainAtLatestAmalgamation root gizmo gadget
  git_ path ["add", "-A"]
  staged <- git path ["diff", "--cached", "--name-status"]
  let message = maybe ("scratchpad submission from " ++ agent) id (option "--message" argv)
  if null (trimWhitespace staged)
    then RW.putStrLn "scratchpad-submit: nothing new to commit"
    else do
      git_ path ["-c", "user.name=Forks", "-c", "user.email=forks@local", "commit", "-q", "-m", message]
      RW.putStrLn ("scratchpad-submit: committed " ++ show (length (lines staged)) ++ " path(s)")
  git_ path ["push", "-q", "-f", "origin", "HEAD:refs/heads/" ++ lane]
  RW.putStrLn ("scratchpad-submit: pushed " ++ lane)
  -- Bring the integration branch up to main before amalgamating. main moves
  -- while a scratchpad is open, and promote pushes integration to main as a
  -- fast forward, so a stale integration branch makes the whole submission fail
  -- at the last step with a non-fast-forward rejection.
  -- Clear worktrees left registered by an interrupted run. Amalgamation and
  -- promotion each add one, and a failure part way through leaves the record
  -- behind so the next attempt cannot recreate it.
  git_ root ["worktree", "prune"]
  -- force-with-lease compares against the remote-tracking ref, so any landing
  -- that moved integration since this process last fetched makes the lease read
  -- as stale and the align is rejected. Refresh the tracking refs first.
  fetchOrigin root
  -- main moves while a scratchpad is open, so the lane may no longer descend
  -- from the commit the open epoch requires, and the submission is refused
  -- before it begins. Replay onto the freshly aligned target first: renewal
  -- applied on the way in rather than only on the way out, which is what makes
  -- a long-lived scratchpad workable instead of a race against landings. The
  -- lane was pushed above, so the work is already recorded before this runs.
  renewScratchpadOnto gizmo gadget agent (targetRef gizmo gadget)
  replayBase <- readScratchpadBase root gizmo gadget agent
  unless (replayBase == Just expectedMain) $
    fail
      ( "scratchpad-submit: replay is not based on current main "
          ++ expectedMain
          ++ "; renew the scratchpad before submission"
      )
  -- Accelerator acceptance is part of the submitted replay, not a follow-up
  -- mutation of the live tree.  If promotion fails this record remains only on
  -- the agent lane.  If promotion succeeds the work and its ordering evidence
  -- reach main atomically, which unblocks the next queued agent.
  stageAcceleratorAcceptances path gizmo gadget agent planViews
  git_ path ["add", "-A"]
  replayed <- git path ["diff", "--cached", "--name-status"]
  unless (null (trimWhitespace replayed)) $ do
    git_ path ["-c", "user.name=Forks", "-c", "user.email=forks@local", "commit", "-q", "-m", message]
    RW.putStrLn ("scratchpad-submit: replayed onto " ++ targetRef gizmo gadget)
  submittedCommit <- trimWhitespace <$> git path ["rev-parse", "HEAD"]
  git_ path ["push", "-q", "-f", "origin", "HEAD:refs/heads/" ++ lane]
  submittedQueue <- captureReplayQueue path (fromMaybe expectedMain replayBase)
  publishReplayQueue root gizmo gadget agent "submitting" expectedMain submittedQueue
  -- Everything through this commit is now the submitted replay. Recording it
  -- prevents the post-promotion renewal from treating the same replay as new
  -- work and staging it a second time.
  recordScratchpadBase root gizmo gadget agent submittedCommit
  requireUnchangedSubmissionBase root gizmo gadget expectedMain
  epochOpen <- gadgetAcceptanceEpochOpen root gizmo gadget
  if epochOpen
    then gadgetAcceptEpoch gizmo gadget agent
    else RW.putStrLn "scratchpad-submit: no acceptance epoch yet; first amalgamation will open it"
  requireMainCommit root expectedMain
  amalgamateGadget ["--agents", agent, "--apply"] gizmo gadget
  requireMainCommit root expectedMain
  gadgetPromote gizmo gadget
  RW.putStrLn ("scratchpad-submit: promoted " ++ gizmo ++ "/" ++ gadget)
  promotedMain <- commitOf root mainRef
  propagatePromotedPaths root expectedMain promotedMain
  -- Renew rather than re-point. Amalgamation has reset the lane, and a blind
  -- checkout here would discard anything the agent had not submitted. Renewal
  -- carries that work over. Promotion is the transaction boundary: a renewal
  -- or Callsign failure after this point must not leave a supervisor job that
  -- retries an already accepted submission.
  renewal <- try (scratchpadRenew gizmo gadget agent) :: IO (Either SomeException ())
  case renewal of
    Right () -> pure ()
    Left problem -> RW.putStrLn ("scratchpad-submit: promoted; scratchpad renewal needs attention: " ++ show problem)
  finalBase <- fromMaybe expectedMain <$> readScratchpadBase root gizmo gadget agent
  let finalState = either (const "complete-renewal-failed") (const "complete") renewal
  reported <- try (publishReplayQueue root gizmo gadget agent finalState finalBase []) :: IO (Either SomeException ())
  case reported of
    Right () -> pure ()
    Left problem -> RW.putStrLn ("scratchpad-submit: promoted; Callsign completion report failed: " ++ show problem)

-- | Materialise the exact promotion delta into the live collection before the
-- submission reports success. Promotion is not complete while origin/main and
-- the installer target describe different source trees.
propagatePromotedPaths :: FilePath -> String -> String -> IO ()
propagatePromotedPaths root before after = do
  changed <- lines <$> git root ["diff", "--name-only", before, after]
  forM_ [path | path <- changed, not (null (trimWhitespace path))] $ \path -> do
    carried <- targetRefCarriesPath root after path
    if carried
      then git_ root ["checkout", after, "--", path]
      else do
        let target = root </> path
        filePresent <- doesFileExist target
        directoryPresent <- doesDirectoryExist target
        when filePresent (removeFile target)
        when directoryPresent (removeDirectoryRecursive target)
  RW.putStrLn ("scratchpad-submit: propagated " ++ show (length changed) ++ " promoted path(s) into installer target")

-- | Drain every durable submission queue and prove the collection is quiet.
-- This is the gate to run before installation. A queue is not exhausted while
-- a durable job remains, a scratchpad holds unsubmitted bytes, an agent lane is
-- ahead of main, or the installer target differs from promoted main.
queueQuiesce :: IO ()
queueQuiesce = do
  root <- getCurrentDirectory
  -- One fetched snapshot is the consistency boundary for this pass. Re-fetching
  -- independently in promotion, lane inspection and worktree sync added three
  -- network round trips while letting each phase reason about a different view.
  fetchOrigin root
  drainAllQueues root
  promoteOutstandingIntegrationsIfNeededNoFetch root
  driftAcceptUntilQuiet 0
  outstandingPads <- unsubmittedScratchpads root
  outstandingLanes <- unpromotedAgentLanesNoFetch root
  unless (null outstandingPads && null outstandingLanes) $ do
    RW.putStrLn "queue-quiesce: implementing agents are not quiet"
    mapM_ (RW.putStrLn . ("  scratchpad: " ++)) outstandingPads
    mapM_ (RW.putStrLn . ("  lane: " ++)) outstandingLanes
    fail "queue-quiesce: submit or enqueue every reported implementation before installation"
  worktreeSyncCli ["--no-fetch"]
  remaining <- QueueSupervisor.allPendingJobs root
  unless (null remaining) (fail "queue-quiesce: durable jobs appeared during final synchronization")
  RW.putStrLn "queue-quiesce: queues exhausted; lanes quiet; scratchpads quiet; installer target matches promoted main"

drainAllQueues :: FilePath -> IO ()
drainAllQueues root = do
  jobs <- QueueSupervisor.allPendingJobs root
  let targets = nub [(QueueSupervisor.jobGizmo job, QueueSupervisor.jobGadget job) | job <- jobs]
  forM_ targets $ \(gizmo, gadget) -> scratchpadSupervise gizmo gadget []
  after <- QueueSupervisor.allPendingJobs root
  unless (null after) $ do
    mapM_ (RW.putStrLn . ("  waiting job: " ++) . show) after
    fail "queue-quiesce: durable queue could not be exhausted"

-- | Promotion is part of exhausting a local queue.  An accepted integration
-- may have been based on an older main after another gadget advanced.  Replay
-- only the commits whose patches are absent from current main, then move the
-- integration ref to the resulting promoted head.  This preserves advancing
-- content without restoring the obsolete side of the branch.
-- | Run the promotion pass only when an integration actually carries work.
--
-- The pass costs roughly two dozen git round trips before it can discover it
-- has nothing to do: a fetch per integration ref, plus -- for every ref that
-- merely trails promoted main -- a force-align, which is itself a push and
-- another fetch.  None of that moves content.
--
-- Trailing main is not work.  A ref holding no commits that main lacks has
-- nothing to promote, so realigning it is bookkeeping; and it is bookkeeping
-- that undoes itself, because promoting any one gadget advances main and
-- leaves every other integration ref trailing again.  That is why a collection
-- with nothing outstanding still reported twelve retirements on every run, and
-- paid for all of them, only to repeat the same twelve on the next run.
--
-- The gate reuses 'absentPatchCommits' -- the predicate the pass itself uses to
-- choose between promoting and realigning -- so the two cannot disagree about
-- what counts as outstanding.  Everything else quiesce guarantees is untouched:
-- durable jobs are still drained, governed drift is still captured, and the
-- installer target is still synchronised.
promoteOutstandingIntegrationsIfNeeded :: FilePath -> IO ()
promoteOutstandingIntegrationsIfNeeded root = do
  fetchOrigin root
  promoteOutstandingIntegrationsIfNeededNoFetch root

promoteOutstandingIntegrationsIfNeededNoFetch :: FilePath -> IO ()
promoteOutstandingIntegrationsIfNeededNoFetch root = do
  refs <- lines <$> git root ["for-each-ref", "--format=%(refname)", "refs/remotes/origin/gadgets/"]
  outstanding <- filterM carriesWork (mapMaybe integrationIdentity refs)
  if null outstanding
    then RW.putStrLn "queue-quiesce: no integration carries unpromoted commits; promotion pass skipped"
    else do
      forM_ outstanding $ \(_, gizmo, gadget) ->
        RW.putStrLn ("queue-quiesce: " ++ gizmo ++ "/" ++ gadget ++ " carries unpromoted commits")
      promoteOutstandingIntegrations root
  where
    carriesWork (ref, _, _) = not . null <$> absentPatchCommits root ref

promoteOutstandingIntegrations :: FilePath -> IO ()
promoteOutstandingIntegrations root = do
  fetchOrigin root
  refs <- lines <$> git root ["for-each-ref", "--format=%(refname)", "refs/remotes/origin/gadgets/"]
  forM_ (mapMaybe integrationIdentity refs) $ \(ref, gizmo, gadget) -> do
    absent <- absentPatchCommits root ref
    if null absent
      then realignIntegration root ref gizmo gadget
      else promoteIntegrationDelta root ref gizmo gadget absent
    fetchOrigin root
  bridgeEquivalentLaneHistories root

integrationIdentity :: String -> Maybe (String, String, String)
integrationIdentity ref =
  case stripPrefix "refs/remotes/origin/gadgets/" ref of
    Just rest -> case splitDirectories rest of
      [gizmo, gadget, "main"] -> Just (ref, gizmo, gadget)
      _ -> Nothing
    Nothing -> Nothing

absentPatchCommits :: FilePath -> String -> IO [String]
absentPatchCommits root ref = do
  rows <- lines <$> git root ["cherry", mainRef, ref]
  pure [commit | row <- rows, ('+' : ' ' : commit) <- [row]]

realignIntegration :: FilePath -> String -> String -> String -> IO ()
realignIntegration root ref gizmo gadget = do
  current <- commitOf root ref
  promoted <- commitOf root mainRef
  when (current /= promoted) $ do
    forceAlign root (integrationBranch gizmo gadget) mainRef
    RW.putStrLn ("queue-quiesce: retired already-promoted integration " ++ gizmo ++ "/" ++ gadget)

-- | Replay one absent commit onto current main.
--
-- 'git cherry' selects by patch-id. After a collection re-init, or after
-- another gadget's promotion already carried the same tree, the pick applies
-- as an empty commit: working tree clean, cherry-pick still in progress.
-- Treating that as a hard failure stopped every installer at queue-quiesce.
-- Skip the empty pick and continue; a dirty tree is still a real conflict.
cherryPickAdvancing :: FilePath -> String -> IO ()
cherryPickAdvancing w commit = do
  (code, out, err) <- gitCapture w ["cherry-pick", commit]
  case code of
    ExitSuccess -> pure ()
    ExitFailure _ -> do
      dirty <- git w ["status", "--porcelain"]
      if not (null (trimWhitespace dirty))
        then fail ("git cherry-pick " ++ commit ++ " failed in " ++ w ++ "\n" ++ out ++ err)
        else do
          inProgress <- gitMaybe w ["rev-parse", "-q", "--verify", "CHERRY_PICK_HEAD"]
          case inProgress of
            Nothing ->
              RW.putStrLn ("queue-quiesce: cherry-pick " ++ take 8 commit ++ " already present; continuing")
            Just _ -> do
              git_ w ["cherry-pick", "--skip"]
              RW.putStrLn ("queue-quiesce: skipped empty cherry-pick " ++ take 8 commit)

promoteIntegrationDelta :: FilePath -> String -> String -> String -> [String] -> IO ()
promoteIntegrationDelta root ref gizmo gadget absent = do
  expectedIntegration <- commitOf root ref
  w <- worktree root ("promotions" </> "quiesce-" ++ gizmo ++ "-" ++ gadget) mainRef
  let finish = removeWorktree root w
  (do
      forM_ absent $ \commit -> cherryPickAdvancing w commit
      -- Keep the accepted lineage without letting its older tree win.  The
      -- replayed patches supply content; this merge supplies ancestry.
      git_ w ["merge", "-s", "ours", "--no-edit", ref]
      stampPromotion w gizmo gadget
      git_ w ["push", "-q", "origin", "HEAD:refs/heads/main"]
      git_ w
        [ "push",
          "-q",
          "--force-with-lease=" ++ integrationBranch gizmo gadget ++ ":" ++ expectedIntegration,
          "origin",
          "HEAD:refs/heads/" ++ integrationBranch gizmo gadget
        ]
      RW.putStrLn
        ( "queue-quiesce: promoted "
            ++ show (length absent)
            ++ " advancing commit(s) for "
            ++ gizmo
            ++ "/"
            ++ gadget
        )
    ) `finally` finish

-- | Patch-equivalent lanes are already accepted in content but may retain old
-- commit identities after a transplant.  Join that history with the promoted
-- line using the current tree, so acceptance requirements remain meaningful
-- and the lanes become genuinely exhausted rather than merely ignored.
bridgeEquivalentLaneHistories :: FilePath -> IO ()
bridgeEquivalentLaneHistories root = do
  fetchOrigin root
  refs <- lines <$> git root ["for-each-ref", "--format=%(refname)", "refs/remotes/origin/gadget-agents/"]
  equivalent <- filterM equivalentDivergence refs
  unless (null equivalent) $ do
    w <- worktree root ("promotions" </> "quiesce-equivalent-lanes") mainRef
    let finish = removeWorktree root w
    (do
        forM_ equivalent $ \ref -> git_ w ["merge", "-s", "ours", "--no-edit", ref]
        git_ w ["push", "-q", "origin", "HEAD:refs/heads/main"]
        RW.putStrLn ("queue-quiesce: joined " ++ show (length equivalent) ++ " patch-equivalent lane histories")
      ) `finally` finish
    fetchOrigin root
  where
    equivalentDivergence ref = do
      ancestor <- isJust <$> gitMaybe root ["merge-base", "--is-ancestor", ref, mainRef]
      absent <- absentPatchCommits root ref
      pure (not ancestor && null absent)

driftAcceptUntilQuiet :: Int -> IO ()
driftAcceptUntilQuiet attempts = do
  root <- getCurrentDirectory
  entries <- governedDriftEntries root
  if null entries
    then pure ()
    else do
      when (attempts >= 8) (fail "queue-quiesce: governed live capture did not converge after eight passes")
      RW.putStrLn ("queue-quiesce: capturing " ++ show (length entries) ++ " out-of-queue governed path(s)")
      driftAccept "queue-supervisor"
      driftAcceptUntilQuiet (attempts + 1)

unsubmittedScratchpads :: FilePath -> IO [FilePath]
unsubmittedScratchpads root = do
  paths <- nub . concat <$> mapM scratchpadRoots (Scratchpad.scratchpadSearchRoots root)
  filterM carriesWork paths
  where
    carriesWork path = do
      status <- git path ["status", "--porcelain=v1", "--untracked-files=all"]
      headCommit <- trimWhitespace <$> git path ["rev-parse", "HEAD"]
      absent <- absentPatchCommits root headCommit
      pure (not (null (trimWhitespace status)) || not (null absent))

unpromotedAgentLanes :: FilePath -> IO [String]
unpromotedAgentLanes root = do
  fetchOrigin root
  unpromotedAgentLanesNoFetch root

unpromotedAgentLanesNoFetch :: FilePath -> IO [String]
unpromotedAgentLanesNoFetch root = do
  refs <- lines <$> git root ["for-each-ref", "--format=%(refname)", "refs/remotes/origin/gadget-agents/"]
  filterM (isGenuinelyOutstandingLane root) refs

-- | A lane carrying commits absent from main is not by itself proof that an
-- agent is still mid-work: 'gadgetCrash' pushes to the lane before it
-- verifies or promotes, holding that exact gizmo/gadget's submission lock for
-- the whole attempt, and cleans the lane back up on any failure once it
-- releases the lock. Reading the lane during that narrow window reported an
-- already-finished, already-reported failure as if someone were still
-- working on it -- exactly the false positive this check exists to rule out.
-- Waiting out a held lock before judging closes that window instead of
-- merely shrinking it.
--
-- The wait is bounded rather than following the lock's own hour-long
-- abandonment horizon: queue-quiesce runs on every install, and a landing
-- that is actually still running after two minutes is not the case this
-- exists to smooth over.
isGenuinelyOutstandingLane :: FilePath -> String -> IO Bool
isGenuinelyOutstandingLane root ref = do
  absent <- absentPatchCommits root ref
  if null absent
    then pure False
    else case laneTarget ref of
      Nothing -> pure True
      Just (gizmo, gadget) -> do
        awaitTargetUnlocked root gizmo gadget lockWaitBudgetSeconds
        stillAbsent <- absentPatchCommits root ref
        pure (not (null stillAbsent))

lockWaitBudgetSeconds :: Int
lockWaitBudgetSeconds = 120

awaitTargetUnlocked :: FilePath -> String -> String -> Int -> IO ()
awaitTargetUnlocked root gizmo gadget budget = do
  locked <- doesDirectoryExist (QueueSupervisor.lockPath root gizmo gadget)
  when (locked && budget > 0) $ do
    threadDelay 1000000
    awaitTargetUnlocked root gizmo gadget (budget - 1)

-- | The (gizmo, gadget) a gadget-agents ref names, if the shape matches.
laneTarget :: String -> Maybe (String, String)
laneTarget ref =
  case stripPrefix "refs/remotes/origin/gadget-agents/" ref of
    Just rest -> case splitDirectories rest of
      [gizmo, gadget, _agent] -> Just (gizmo, gadget)
      _ -> Nothing
    Nothing -> Nothing

-- | Refuse to start a scratchpad submission while integration contains an
-- amalgamation that main has not yet received. If integration is merely behind
-- main (normally by a promotion receipt), moving it forward is safe. Diverged
-- refs require manual reconciliation.
requireMainAtLatestAmalgamation :: FilePath -> String -> String -> IO String
requireMainAtLatestAmalgamation root gizmo gadget = do
  fetchOrigin root
  let integrationRef = targetRef gizmo gadget
  mainCommit <- commitOf root mainRef
  integrationCommit <- commitOf root integrationRef
  if mainCommit == integrationCommit
    then pure mainCommit
    else do
      mainHasIntegration <- refDescendsFrom root integrationCommit mainRef
      integrationHasMain <- refDescendsFrom root mainCommit integrationRef
      case (mainHasIntegration, integrationHasMain) of
        (True, False) -> do
          forceAlign root (integrationBranch gizmo gadget) mainRef
          fetchOrigin root
          aligned <- commitOf root integrationRef
          unless (aligned == mainCommit) $
            fail "scratchpad-submit: integration changed while aligning it to main"
          pure mainCommit
        (False, True) ->
          fail
            ( "scratchpad-submit: main is not up to date with the most recent amalgamation "
                ++ integrationCommit
                ++ "; promote it before submitting a scratchpad"
            )
        _ ->
          fail
            ( "scratchpad-submit: main and integration have diverged (main "
                ++ mainCommit
                ++ ", integration "
                ++ integrationCommit
                ++ "); reconcile them before submitting a scratchpad"
            )

-- | The replay was constructed on this exact main commit. Both refs must still
-- name it immediately before the acceptance/amalgamation sequence starts.
requireUnchangedSubmissionBase :: FilePath -> String -> String -> String -> IO ()
requireUnchangedSubmissionBase root gizmo gadget expected = do
  fetchOrigin root
  requireRefCommit root "main" mainRef expected
  requireRefCommit root "integration" (targetRef gizmo gadget) expected

requireMainCommit :: FilePath -> String -> IO ()
requireMainCommit root expected = do
  fetchOrigin root
  requireRefCommit root "main" mainRef expected

requireRefCommit :: FilePath -> String -> String -> String -> IO ()
requireRefCommit root label ref expected = do
  actual <- commitOf root ref
  unless (actual == expected) $
    fail
      ( "scratchpad-submit: "
          ++ label
          ++ " moved from replay base "
          ++ expected
          ++ " to "
          ++ actual
          ++ "; renew and resubmit"
      )

gadgetAcceptanceEpochOpen :: FilePath -> String -> String -> IO Bool
gadgetAcceptanceEpochOpen root gizmo gadget = do
  indexText <- gitRawMaybe root ["show", targetRef gizmo gadget ++ ":" ++ gadgetAcceptanceIndexPath gizmo gadget]
  pure $ case indexText >>= firstStringField "required_commit" of
    Just _ -> True
    Nothing -> False

-- | Prefer the short sibling location and migrate a legacy worktree safely.
--
-- git owns worktree relocation: moving the directory directly would leave the
-- repository's worktree registry pointing at a path that no longer exists.
activeScratchpadPath :: FilePath -> String -> String -> String -> IO FilePath
activeScratchpadPath root gizmo gadget agent = do
  let current = Scratchpad.scratchpadPath root gizmo gadget agent
      legacy = Scratchpad.legacyScratchpadPath root gizmo gadget agent
  currentExists <- doesDirectoryExist current
  legacyExists <- doesDirectoryExist legacy
  case (currentExists, legacyExists) of
    (True, True) ->
      fail
        ( "scratchpad exists at both current and legacy locations for "
            ++ gizmo
            ++ "/"
            ++ gadget
            ++ "/"
            ++ agent
            ++ "\n  current: "
            ++ current
            ++ "\n  legacy:  "
            ++ legacy
        )
    (True, False) -> pure current
    (False, True) -> do
      createDirectoryIfMissing True (takeDirectory current)
      git_ root ["worktree", "move", legacy, current]
      RW.putStrLn ("scratchpad: migrated to short path " ++ current)
      pure current
    (False, False) -> pure current

-- | Existing scratchpads and whether each carries a current replay.
scratchpadList :: IO ()
scratchpadList = do
  root <- getCurrentDirectory
  paths <- nub . concat <$> mapM scratchpadRoots (Scratchpad.scratchpadSearchRoots root)
  if null paths
    then RW.putStrLn "scratchpads: none open"
    else do
      RW.putStrLn ("scratchpads: " ++ show (length paths) ++ " open")
      mapM_ (reportScratchpad root) paths

scratchpadRoots :: FilePath -> IO [FilePath]
scratchpadRoots base = do
  exists <- doesDirectoryExist base
  if not exists
    then pure []
    else do
      isPad <- doesDirectoryExist (base </> ".git")
      hasGitFile <- doesFileExist (base </> ".git")
      if isPad || hasGitFile
        then pure [base]
        else do
          entries <- listDirectory base
          fmap concat (mapM (scratchpadRoots . (base </>)) entries)

reportScratchpad :: FilePath -> FilePath -> IO ()
reportScratchpad root path = do
  status <- git path ["status", "--porcelain", "-uall"] `catch` \(_ :: SomeException) -> pure ""
  branch <- git path ["rev-parse", "--abbrev-ref", "HEAD"] `catch` \(_ :: SomeException) -> pure "?"
  let replayPaths = length [row | row <- lines status, not (null (trimWhitespace row))]
  RW.putStrLn ("  " ++ makeRelative root path)
  RW.putStrLn ("    lane:      " ++ trimWhitespace branch)
  RW.putStrLn
    ( "    current replay: "
        ++ (if replayPaths == 0 then "none" else show replayPaths ++ " path(s)")
    )

-- | Accept every governed live-tree edit into governed history, one gadget at
-- a time. The fingerprint waiver makes direct edits lawful; this is what makes
-- them landed. Drift against the promoted ref is grouped by owning gadget,
-- copied into the agent's scratchpad, and submitted through the same
-- acceptance, amalgamation and promotion route as any other work.
-- | Capture live-tree drift straight onto main.
--
-- Drift is generated content the collection produced about itself -- refreshed
-- lifecycle records, regenerated projects, acceptance bookkeeping. It is not an
-- agent's work, and treating it as such was ruinous: capturing a single file
-- opened a scratchpad, wrote a replay snapshot, submitted a lane, amalgamated
-- it, and promoted the result, which is six worktrees and a clone to record one
-- regenerated line. On this repository that is minutes, and it ran on every
-- installer pass.
--
-- So it is committed the way it is produced: directly. One worktree at main,
-- the drifted paths copied in, one commit, and a fast-forward of main and the
-- integration ref together. No lane, no epoch, no amalgamation -- there is no
-- second history here to interleave, only the tree describing itself.
driftAccept :: String -> IO ()
driftAccept agent = do
  root <- getCurrentDirectory
  fetchOrigin root
  entries <- governedDriftEntries root
  let (targets, orphans) = groupDriftByGadget entries
  when (null entries) (RW.putStrLn "drift-accept: nothing to accept; tree reads clean")
  forM_ orphans $ \(_, path) ->
    RW.putStrLn ("drift-accept: no owning gadget for " ++ path ++ "; land it another way")
  forM_ (M.toList targets) $ \((gizmo, gadget), paths) -> do
    RW.putStrLn ("drift-accept: " ++ gizmo ++ "/" ++ gadget ++ " (" ++ show (length paths) ++ " path(s))")
    -- Only the directories being written. Drift overwrites named paths and
    -- commits; it never reads the rest of the tree, so materialising it is pure
    -- cost -- and most of that tree is the installer payload and site images.
    let cone = nub [takeDirectory path | (_, path) <- paths, not (null (takeDirectory path))]
    w <- sparseWorktree root ("drift" </> gizmo ++ "-" ++ gadget) mainRef cone
    let carry (status, path) = do
          let source = root </> path
              target = w </> path
          if "deleted" `isPrefixOf` status
            then do
              present <- doesFileExist target
              when present (removeFile target)
            else do
              createDirectoryIfMissing True (takeDirectory target)
              copyFile source target
    mapM_ carry paths
    git_ w ["add", "-A"]
    staged <- git w ["diff", "--cached", "--name-only"]
    if null (trimWhitespace staged)
      then RW.putStrLn "  already accepted; nothing to commit"
      else do
        git_ w
          [ "-c", "user.name=Forks",
            "-c", "user.email=forks@local",
            "commit", "-q", "-m",
            "drift-accept: capture live-tree work from " ++ agent
          ]
        git_ w ["push", "-q", "origin", "HEAD:refs/heads/main"]
        git_ w ["push", "-q", "origin", "HEAD:refs/heads/" ++ integrationBranch gizmo gadget]
        RW.putStrLn ("  accepted into " ++ gizmo ++ "/" ++ gadget)
    removeWorktree root w

governedDriftEntries :: FilePath -> IO [(String, FilePath)]
governedDriftEntries root = do
  raw <- statusAgainstRef root mainRef
  let rows = [row | row <- lines raw, not (null (trimWhitespace row))]
  pure
    [ entry
    | Just entry <- map parseDriftRow rows,
      not (deletionDrift (fst entry)),
      not (ignoredDrift (snd entry)),
      governedLivePath (snd entry)
    ]

-- | A local absence is not a removal to promote.
--
-- Drift is read by diffing this working tree against promoted main, so a path
-- main carries and this tree does not appears here as a deletion. That is
-- almost never an intentional removal. It is content that landed through some
-- lane and has not been propagated into this checkout yet -- routine, because
-- the installer target is synchronised by path rather than by moving HEAD, and
-- this checkout habitually trails promoted main.
--
-- Capturing it was actively destructive. The absence went back through the
-- queue-supervisor lane, and amalgamating that lane replayed it onto the
-- integration ref as a deletion, so work that had just landed was reverted by a
-- commit whose entire content was the removal. A patch could land a file, watch
-- it promote, and find it deleted again in the same run, with the build then
-- passing because the landed bytes were no longer there to compile.
--
-- Additions and modifications still capture: those are bytes this tree holds
-- that main lacks, which is what drift is for. Deleting a governed path is a
-- deliberate act and belongs in a patch that says so, not in a drift sweep.
deletionDrift :: String -> Bool
deletionDrift label = trimWhitespace label == "deleted"

-- | Group drift rows under the gizmo and gadget that own them. A governed path
-- reads <gizmo>.gizmo/<gadget>.wires/..., and anything else has no owner here.
groupDriftByGadget :: [(String, FilePath)] -> (M.Map (String, String) [(String, FilePath)], [(String, FilePath)])
groupDriftByGadget = foldr place (M.empty, [])
  where
    place entry@(_, path) (grouped, orphans) =
      case gadgetOfPath path of
        Just key -> (M.insertWith (++) key [entry] grouped, orphans)
        Nothing -> (grouped, entry : orphans)

-- | Everything the guard can refuse on must have an owner that can rescue it.
--
-- This used to name three collection-level paths -- versions.config, notes/,
-- callsign-chat/ -- and return Nothing for the rest, while the guard refused on
-- any authored path anywhere. The gap between those two sets was a deadlock,
-- not an inconvenience: a one-line edit to run/land.bat made worktree-guard
-- refuse every landing, and made queue-quiesce fail at worktree-sync without
-- having captured the file, because capture required an owner and this returned
-- none. The tool for clearing drift could then neither rescue that file nor get
-- past it, leaving only a hand revert or --allow-unlanded, which discards the
-- work. That is the shape of most of the "blocked by drift" incidents.
--
-- So the fallback owns what the gizmo/gadget rule does not. Collection-level
-- content belongs to machine/self, which is exactly the convention the three
-- named paths already expressed -- they were instances of a rule, written out
-- as exceptions. Nothing new is captured that was not already refused:
-- 'ignoredDrift' still excludes generated directories and unauthored
-- extensions, so build output, bin, forks, shipments and .pads are untouched.
gadgetOfPath :: FilePath -> Maybe (String, String)
gadgetOfPath path =
  case slashSegments (slashKey path) of
    (gz : wr : _ : _)
      | ".gizmo" `isSuffixOf` gz && ".wires" `isSuffixOf` wr ->
          Just (dropNameSuffix ".gizmo" gz, dropNameSuffix ".wires" wr)
    _ -> Just ("machine", "self")

slashSegments :: String -> [String]
slashSegments value =
  case break (== '/') value of
    (segment, []) -> [segment]
    (segment, _ : rest) -> segment : slashSegments rest

dropNameSuffix :: String -> String -> String
dropNameSuffix suffix value = take (length value - length suffix) value

-- | Refuse to proceed when the working tree holds unlanded work.
--
-- Landing copies a gizmo directory over the live tree, so anything sitting
-- there un-landed is destroyed with no record and nothing to replay. Relying on
-- an agent to remember that has failed repeatedly, so the check belongs in the
-- machinery rather than in anyone's discipline.
--
-- Paths carried by the incoming patch are excluded: those are precisely what is
-- meant to be replaced. What is refused is collateral -- edits to files the
-- patch says nothing about, which would simply vanish.
--
-- When --gizmo/--gadget/--agent are supplied (as land and crash always do), the
-- guard also enforces the productive-end rule: an agent with governed live-tree
-- edits and no open scratchpad is refused before the destroy check, because the
-- work should never have been typed into the live tree. That turns "about to be
-- eaten" into "you were never supposed to be working here". --allow-unlanded
-- remains the deliberate escape for both refusals.
worktreeGuardCli :: [String] -> IO ()
worktreeGuardCli argv = do
  root <- getCurrentDirectory
  RW.putStrLn "worktree-guard: fetching promoted main and scanning the live tree"
  hFlush stdout
  fetchOrigin root
  let ref = maybe mainRef id (option "--ref" argv)
      allowUnlanded = "--allow-unlanded" `elem` argv
  raw <- statusAgainstRef root ref
  covered <- case option "--patch" argv of
    Nothing -> pure []
    Just patchFile -> do
      text <- RW.readFileStrict patchFile
      length text `seq` pure (map slashKey (extractStringFields "path" text))
  let rows = [row | row <- lines raw, not (null (trimWhitespace row))]
      candidates =
        [ entry
        | Just entry <- map parseDriftRow rows,
          guardCandidate covered entry
        ]
      governedLoose = [entry | entry <- candidates, governedLivePath (snd entry)]
  -- Productive-end discipline, only when land/crash names the agent and lane.
  -- A clean tree with no open scratchpad is still allowed: that is the JSON
  -- patch route, which never edits the live tree.
  case (option "--gizmo" argv, option "--gadget" argv, option "--agent" argv) of
    (Just gizmo, Just gadget, Just agent)
      | not (null governedLoose) && not allowUnlanded -> do
          padOpen <- scratchpadIsOpen root gizmo gadget agent
          unless padOpen $ do
            RW.putStrLn
              ( "worktree-guard: "
                  ++ show (length governedLoose)
                  ++ " governed path(s) edited in the live tree with no open scratchpad for "
                  ++ agent
              )
            mapM_ (\(status, path) -> RW.putStrLn ("  " ++ status ++ "  " ++ path)) governedLoose
            RW.putStrLn
              ( "  you were never supposed to be working here; open a scratchpad first: "
                  ++ "scratchpad-open "
                  ++ gizmo
                  ++ " "
                  ++ gadget
                  ++ " "
                  ++ agent
              )
            RW.putStrLn "  to discard the live-tree edits deliberately, pass --allow-unlanded"
            fail "worktree-guard: refusing live-tree work without an open scratchpad"
      | otherwise -> pure ()
    _ -> pure ()
  -- Refuse only where the tree holds the only durable copy. A local object is
  -- not enough: the exact bytes must be reachable from a ref the refresh leaves
  -- behind.
  refs <- survivingGuardRefs root argv
  recoverable <- mapM (recoverableContent root refs . snd) candidates
  let entries = [entry | (entry, ok) <- zip candidates recoverable, not ok]
  if null entries
    then RW.putStrLn "worktree-guard: clear"
    else do
      RW.putStrLn
        ( "worktree-guard: "
            ++ show (length entries)
            ++ " unlanded path(s) would be destroyed by this operation"
        )
      mapM_ (\(status, path) -> RW.putStrLn ("  " ++ status ++ "  " ++ path)) entries
      RW.putStrLn "  land them, or move them into a scratchpad, before proceeding"
      RW.putStrLn "  to discard them deliberately, pass --allow-unlanded"
      unless allowUnlanded $
        fail "worktree-guard: refusing to destroy unlanded work"

-- | Read status against a target ref without changing HEAD or the index.
--
-- The old implementation used @reset --mixed@ and restored only HEAD.  Merely
-- asking whether a landing was safe therefore silently unstaged every file in
-- the collection.  A diff from the requested tree to the working tree already
-- includes staged and unstaged changes.  Untracked paths are added explicitly.
-- Renames are disabled so each side is represented by the same simple
-- name-status row consumed by 'parseDriftRow'.
-- LLAMBDA-DESIGN:GOV-NONMUTATING-DRIFT
statusAgainstRef :: FilePath -> String -> IO String
statusAgainstRef root ref = do
  changed <- git root ["diff", "--name-status", "--no-renames", ref, "--"]
  untracked <- git root ["ls-files", "--others", "--exclude-standard"]
  pure
    ( unlines
        ( lines changed
            ++ ["?? " ++ path | path <- lines untracked, not (null (trimWhitespace path))]
        )
    )

-- | Whether the named agent already has a scratchpad worktree for this gadget.
--
-- Presence of the worktree directory is the whole test: scratchpad-open creates
-- it and never recreates an existing one, so a directory here means the agent
-- was routed onto a lane rather than into the live tree.
scratchpadIsOpen :: FilePath -> String -> String -> String -> IO Bool
scratchpadIsOpen root gizmo gadget agent = do
  anyM isScratchpad (Scratchpad.scratchpadCandidates root gizmo gadget agent)
  where
    isScratchpad path = do
      isDir <- doesDirectoryExist path
      if not isDir
        then pure False
        else do
          hasGitDir <- doesDirectoryExist (path </> ".git")
          hasGitFile <- doesFileExist (path </> ".git")
          pure (hasGitDir || hasGitFile)

anyM :: Monad m => (a -> m Bool) -> [a] -> m Bool
anyM predicate values = or <$> mapM predicate values

-- | Paths landing actually refreshes, and therefore the only live-tree surfaces
-- the productive-end discipline must police. Build noise and forks working
-- state are already excluded by ignoredDrift before this is consulted.
-- | Defined from 'gadgetOfPath' rather than restating it.
--
-- These two answered the same question -- "is this path something the
-- collection governs?" -- from two separate lists, and the lists disagreed.
-- Deriving one from the other makes the invariant the guard depends on
-- structural: anything with an owner can be captured, and capture is offered
-- for exactly what refusal is based on.
governedLivePath :: FilePath -> Bool
governedLivePath = isJust . gadgetOfPath

-- | Bring the live working tree up to the promoted state.
--
-- Landing copies the governed gizmo over the tree as its final step, but a
-- scratchpad submission stops at promotion: the work reaches main while the
-- tree still holds the old content. With no way to advance the tree that gap
-- is permanent, and every later landing has to be told about it again.
--
-- Sync is the counterpart to the guard rather than an exception to it. It
-- refuses on the same rule and for the same reason: anything in the tree that
-- the promoted ref does not know about would be overwritten here, so it has to
-- be landed or parked in a scratchpad first.
worktreeSyncCli :: [String] -> IO ()
worktreeSyncCli argv = do
  root <- getCurrentDirectory
  unless ("--no-fetch" `elem` argv) (fetchOrigin root)
  let ref = maybe mainRef id (option "--ref" argv)
  raw <- statusAgainstRef root ref
  let rows = [row | row <- lines raw, not (null (trimWhitespace row))]
      entries =
        [ entry
        | Just entry <- map parseDriftRow rows,
          not (ignoredDrift (snd entry))
        ]
  -- Status alone cannot separate the two cases that matter. Once the index has
  -- been reset to the promoted ref, a file the tree has simply not caught up
  -- with and a file an agent has edited both report as "modified", so refusing
  -- on status would refuse precisely the staleness this command exists to fix.
  known <- mapM (recoverableContent root [ref] . snd) entries
  let novel = [entry | (entry, ok) <- zip entries known, not ok]
  unless (null novel || "--allow-unlanded" `elem` argv) $ do
    RW.putStrLn
      ( "worktree-sync: "
          ++ show (length novel)
          ++ " unlanded path(s) would be overwritten by this sync"
      )
    mapM_ (\(status, path) -> RW.putStrLn ("  " ++ status ++ "  " ++ path)) novel
    RW.putStrLn "  land them, or move them into a scratchpad, before syncing"
    RW.putStrLn "  to discard them deliberately, pass --allow-unlanded"
    fail "worktree-sync: refusing to overwrite unlanded work"
  if null entries
    then RW.putStrLn "worktree-sync: already current"
    else do
      memberships <- mapM (targetRefCarriesPath root ref . snd) entries
      let advanced = [entry | (entry, True) <- zip entries memberships]
          removed = [entry | (entry, False) <- zip entries memberships]
      mapM_ (\(_, path) -> git_ root ["checkout", ref, "--", path]) advanced
      forM_ removed $ \(_, path) -> do
        let target = root </> path
        present <- doesFileExist target
        when present (removeFile target)
      RW.putStrLn
        ( "worktree-sync: advanced "
            ++ show (length advanced)
            ++ " path(s) and removed "
            ++ show (length removed)
            ++ " path(s) to "
            ++ ref
        )

targetRefCarriesPath :: FilePath -> String -> FilePath -> IO Bool
targetRefCarriesPath root ref path =
  maybe False (const True)
    <$> gitRawMaybe root ["cat-file", "-e", ref ++ ":" ++ slashKey path]

-- | Whether the tree's copy of a path could still be recovered if overwritten.
--
-- A path the tree no longer holds is trivially recoverable. Otherwise the exact
-- blob must be reachable from a ref the operation preserves. Object existence
-- alone is unsafe: committing creates the blob even when no durable ref will
-- retain it after refresh.
-- LLAMBDA-DESIGN:GOV-REACHABLE-REFS
recoverableContent :: FilePath -> [String] -> FilePath -> IO Bool
recoverableContent root refs path = do
  present <- doesFileExist (root </> path)
  if not present
    then pure True
    else do
      hashed <- gitRawMaybe root ["hash-object", "--", path]
      case fmap trimWhitespace hashed of
        Nothing -> pure False
        Just sha
          | null sha -> pure False
          | otherwise -> blobReachableFrom root refs sha

-- | Refs which survive the live-tree refresh performed by land/crash.
--
-- Merely having a blob in the object database is not recoverability: a local
-- commit can become unreachable as soon as refresh replaces the tree. Main,
-- the gadget integration ref and the named agent lane are the durable lines the
-- operation leaves behind, so at least one of them must reach the exact blob.
survivingGuardRefs :: FilePath -> [String] -> IO [String]
survivingGuardRefs root argv = do
  let requested = maybe mainRef id (option "--ref" argv)
      scoped = case (option "--gizmo" argv, option "--gadget" argv, option "--agent" argv) of
        (Just gizmo, Just gadget, Just agent) ->
          [ targetRef gizmo gadget,
            "origin/" ++ gadgetAgentBranch gizmo gadget agent
          ]
        _ -> []
  filterM (refExists root) (nub (requested : scoped))

blobReachableFrom :: FilePath -> [String] -> String -> IO Bool
blobReachableFrom _ [] _ = pure False
blobReachableFrom root refs sha = do
  objects <- gitRawMaybe root ("rev-list" : "--objects" : refs)
  pure $ case objects of
    Nothing -> False
    Just text -> blobListedInObjects sha text

blobListedInObjects :: String -> String -> Bool
blobListedInObjects sha = any ((== sha) . takeWhile (not . isSpace)) . lines

slashKey :: FilePath -> FilePath
slashKey = map (\c -> if c == '\\' then '/' else c)

guardCandidate :: [FilePath] -> (String, FilePath) -> Bool
guardCandidate covered (_, path) =
  not (ignoredDrift path) && slashKey path `notElem` covered

worktreeDriftCli :: [String] -> IO ()
worktreeDriftCli argv = do
  root <- getCurrentDirectory
  fetchOrigin root
  let ref = maybe mainRef id (option "--ref" argv)
  raw <- statusAgainstRef root ref
  let rows = [row | row <- lines raw, not (null (trimWhitespace row))]
      entries = [entry | Just entry <- map parseDriftRow rows, not (ignoredDrift (snd entry))]
  if null entries
    then RW.putStrLn ("worktree-drift: clean against " ++ ref)
    else do
      RW.putStrLn ("worktree-drift: " ++ show (length entries) ++ " unlanded path(s) against " ++ ref)
      mapM_ (\(status, path) -> RW.putStrLn ("  " ++ status ++ "  " ++ path)) entries

parseDriftRow :: String -> Maybe (String, FilePath)
parseDriftRow row =
  case splitAt 2 row of
    (code, rest) ->
      let path = trimWhitespace rest
       in if null path then Nothing else Just (driftLabel (trimWhitespace code), path)

driftLabel :: String -> String
driftLabel code
  | code == "??" = "new     "
  | 'D' `elem` code = "deleted "
  | 'M' `elem` code = "modified"
  | otherwise = code ++ repeat' (8 - length code) ' '
  where
    repeat' n c = replicate (max 0 n) c

-- | Paths that are never drift.
-- | What a sync must not overwrite, stated as what is authored rather than as
-- what is generated.
--
-- This was a denylist, and a denylist loses a race it cannot win here. Every
-- new kind of tool output arrived unlisted, was mistaken for irreplaceable
-- work, and stopped the installer until somebody added it: first the MSIX
-- payload, whose comment records that it blocked every landing, then the ship
-- tarball, which blocked the installer with a file the collection had produced
-- itself. The list is only ever as complete as the last artefact anybody
-- remembered, so the next one always gets through.
--
-- The layout makes the inverse tractable. Authored files are Haskell modules
-- and package descriptors inside a package, gizmo authority, and prose. They
-- carry a small set of known extensions, and none of them live under a
-- generated directory. Everything else was written by a tool and can be
-- written again, so a sync may replace it freely.
--
-- The bias is deliberate and one-sided. Calling something source when it is not
-- costs a refusal that a person reads and resolves; calling something output
-- when it is not would discard work with no message at all. So the extension
-- list errs wide, and the exclusions are named exactly rather than guessed.
ignoredDrift :: FilePath -> Bool
ignoredDrift = not . authoredSource

authoredSource :: FilePath -> Bool
authoredSource path =
  let key = slashKey path
      segments = splitDirectories key
      name = map toLower (takeFileName key)
   in not (any (`elem` generatedDirectories) segments)
        && notElem name generatedFiles
        -- Not by extension: the manifest is .json and the chunk list is not,
        -- but both are rewritten with a fresh digest by every connector build.
        && not (".msix." `isInfixOf` name)
        && map toLower (takeExtension name) `elem` authoredExtensions

-- | Directories whose entire contents a tool owns.
--
-- forks and docs/forks are governance bookkeeping, .forks and .pads are where
-- lane worktrees and scratchpads live, and the rest are build output. Work
-- happens inside a scratchpad, but the scratchpad is not itself the work.
generatedDirectories :: [String]
generatedDirectories =
  [ "dist-newstyle",
    ".wires-cabal",
    ".wires-verification",
    ".buttons",
    ".codebase-safety",
    "bin",
    "shipments",
    "forks",
    ".forks",
    ".pads",
    "node_modules",
    ".git"
  ]

-- | Generated files that sit among authored ones and share their extensions.
--
-- Every one is regenerated from the gadget authority, and each carries absolute
-- machine paths, so none is portable and none is ever worth preserving. They
-- are named individually because their extensions -- .bat, .sh, .project -- are
-- otherwise perfectly ordinary source.
generatedFiles :: [String]
generatedFiles =
  [ "cabal.project",
    "onepush.bat",
    "onepush.sh",
    "uninstaller.bat",
    "uninstaller.sh",
    "deploy-to-projects.bat",
    "deploy-to-projects.sh",
    "deploy-to-top.bat",
    "deploy-to-top.sh",
    "clean.bat",
    "llambda-local-connector-install.ps1"
  ]

authoredExtensions :: [String]
authoredExtensions =
  [ ".hs",
    ".lhs",
    ".cabal",
    ".nut",
    ".bolt",
    ".cog",
    ".garrage",
    ".gadgets",
    ".plan",
    ".md",
    ".txt",
    ".css",
    ".html",
    ".js",
    ".ts",
    ".json",
    ".yml",
    ".yaml",
    ".toml",
    ".bat",
    ".sh",
    ".ps1"
  ]

trimWhitespace :: String -> String
trimWhitespace = dropWhile isSpace . reverse . dropWhile isSpace . reverse

replayPlanCli :: [String] -> IO ()
replayPlanCli argv = do
  root <- getCurrentDirectory
  fetchOrigin root
  let refs = case positionals argv of
        [] -> [mainRef]
        xs -> xs
  rows <- mapM (planRow root) refs
  let plan = obj [("format", JString "LS_FORK_REPLAY_PLAN_V1"), ("refs", JArray rows), ("ref_count", JNumber (show (length rows)))]
  case option "--output" argv of
    Just out -> RW.writeFileTextAs out (encodeJsonPretty plan ++ "\n")
    Nothing -> RW.putStrLn (encodeJsonPretty plan)

planRow :: FilePath -> String -> IO J
planRow root raw = do
  ref <- bestRef root raw
  exists <- refExists root ref
  if not exists
    then pure $ obj [("ref", JString ref), ("exists", JBool False), ("classification", JString "missing-ref"), ("safe_for_destructive_replay", JBool False)]
    else do
      paths <- ledgerPaths root ref
      infos <- mapM (ledgerInfo root ref) paths
      let missing = any infoMissing infos
          replayCount = sum (map infoCount infos)
          classification
            | missing = "missing-replay-payload"
            | null paths = "no-ledger"
            | replayCount > 0 = "replay-needed"
            | otherwise = "no-replay-needed"
          safe = classification == "replay-needed" || classification == "no-replay-needed"
      headOid <- commitOf root ref
      pure $
        obj
          [ ("ref", JString raw),
            ("exists", JBool True),
            ("head", JString headOid),
            ("classification", JString classification),
            ("safe_for_destructive_replay", JBool safe),
            ("total_replay_count", JNumber (show replayCount)),
            ("total_missing_or_invalid_payload_count", JNumber (show (length (filter infoMissing infos)))),
            ("ledgers", JArray (map infoJson infos))
          ]

data LInfo = LInfo {infoJson :: J, infoMissing :: Bool, infoCount :: Int}

ledgerInfo :: FilePath -> String -> FilePath -> IO LInfo
ledgerInfo root ref path = do
  ledgerText <- gitRaw root ["show", ref ++ ":" ++ path]
  let payloads = extractStringFields "payload_path" ledgerText
  statuses <- forM payloads $ \p -> do
    avail <- jsonAtRefMaybe root ref p
    pure (p, maybe True (const False) avail)
  let missing = any snd statuses
      summaries =
        [ obj
            [ ("payload_path", JString p),
              ("payload_available", JBool (not m)),
              ("payload_valid", JBool (not m))
            ]
          | (p, m) <- statuses
        ]
  pure $
    LInfo
      ( obj
          [ ("path", JString path),
            ("replay_count", JNumber (show (length payloads))),
            ("missing_or_invalid_payload_count", JNumber (show (length (filter snd statuses)))),
            ("branch_entries_to_replay", JArray summaries)
          ]
      )
      missing
      (length payloads)

ledgerPaths :: FilePath -> String -> IO [FilePath]
ledgerPaths root ref = do
  out <- fromMaybe "" <$> gitMaybe root ["ls-tree", "-r", "--name-only", ref, "forks/replay-ledger"]
  pure $ filter isLedger (linesNorm out)

isLedger :: FilePath -> Bool
isLedger p =
  ".json" `isSuffixOf` p
    && not ("forks/replay-ledger/payloads/" `isPrefixOf` p)
    && ( "forks/replay-ledger/gadgets/" `isPrefixOf` p
           || "forks/replay-ledger/refs/" `isPrefixOf` p
       )

-- Amalgamation

amalgamateCli :: [String] -> IO ()
amalgamateCli argv
  | flag "--gadget" argv = case valuesAfter "--gadget" argv of
      (gizmo : gadget : _) -> withGadgetSubmissionLock gizmo gadget (amalgamateGadget argv gizmo gadget)
      _ -> fail "--gadget requires gizmo and gadget"
  | otherwise = amalgamateRepo argv

amalgamateGadget :: [String] -> String -> String -> IO ()
amalgamateGadget argv gizmo gadget = do
  root <- getCurrentDirectory
  fetchOrigin root
  integrationStart <- commitOf root (targetRef gizmo gadget)
  let verifyCmd = option "--verify-command" argv
  roster <- readRoster root
  openAgents <- openScratchpadAgents root gizmo gadget
  let submittedAgents = parseAgents roster argv
      laneAgents = nub (roster ++ submittedAgents ++ openAgents)
  forM_ submittedAgents $ \agent -> do
    let laneBranch = gadgetAgentBranch gizmo gadget agent
        laneRef = "origin/" ++ laneBranch
        integration = targetRef gizmo gadget
    laneExists <- refExists root laneRef
    when laneExists $ do
      requireAmalgamatePush root gizmo gadget agent laneRef
      base <- git root ["merge-base", integration, laneRef]
      lane <- commitOf root laneRef
      integ <- commitOf root integration
      if lane == integ
        then pure ()
        else do
          patch <- normalizeLf . fromMaybe "" <$> gitRawMaybe root ["diff", "--binary", base, laneRef]
          unless (null patch) $ do
            saveGadgetSubmission root gizmo gadget agent patch lane base
            forceAlign root laneBranch integration
            w <- worktree root ("amalgamate-all" </> "gadget-" ++ gizmo ++ "-" ++ gadget ++ "-" ++ agent) integration
            result <- tryGitApply w patch
            unless result $ do
              removeWorktree root w
              fail ("captured submission for " ++ agent ++ " requires manual edit before replay")
            maybe (pure ()) (runShell w) verifyCmd
            git_ w ["add", "-A"]
            diff <- git w ["diff", "--cached", "--name-status"]
            unless (null diff) $
              git_ w ["-c", "user.name=Forks", "-c", "user.email=forks@local", "commit", "-q", "-m", "Amalgamate gadget lane " ++ agent]
            git_ w ["push", "-q", "origin", "HEAD:refs/heads/" ++ integrationBranch gizmo gadget]
            removeWorktree root w
            fetchOrigin root
  integrationEnd <- commitOf root (targetRef gizmo gadget)
  when (integrationEnd /= integrationStart) $ do
    openGadgetAcceptanceEpoch root gizmo gadget (parseAgents roster argv)
    fetchOrigin root
  forM_ laneAgents $ \agent -> forceAlign root (gadgetAgentBranch gizmo gadget agent) (targetRef gizmo gadget)
  renewOpenScratchpads gizmo gadget openAgents
  RW.putStrLn "amalgamate-all complete"

-- | Distribute the newly accepted lane state underneath every open pad.
--
-- A conflict in one agent's current replay cannot hold the accepted patch
-- hostage after integration has already advanced. 'renewScratchpadOnto' leaves
-- that pad untouched and saves both layers, while the remaining pads continue
-- to receive and stack the underlay.
-- LLAMBDA-DESIGN:GOV-SCRATCHPAD-UNDERLAY
renewOpenScratchpads :: String -> String -> [String] -> IO ()
renewOpenScratchpads gizmo gadget agents = do
  root <- getCurrentDirectory
  failures <- fmap catMaybes $ forM agents $ \agent -> do
    open <- scratchpadIsOpen root gizmo gadget agent
    if not open
      then pure Nothing
      else do
        RW.putStrLn ("amalgamate-all: stacking accepted underlay for " ++ agent)
        result <- try (renewScratchpadOnto gizmo gadget agent ("origin/" ++ gadgetAgentBranch gizmo gadget agent)) :: IO (Either SomeException ())
        pure $ case result of
          Right () -> Nothing
          Left problem -> Just (agent, show problem)
  unless (null failures) $ do
    RW.putStrLn ("amalgamate-all: accepted underlay needs manual reconciliation in " ++ show (length failures) ++ " scratchpad(s)")
    forM_ failures $ \(agent, problem) -> RW.putStrLn ("  " ++ agent ++ ": " ++ problem)

openScratchpadAgents :: FilePath -> String -> String -> IO [String]
openScratchpadAgents root gizmo gadget = do
  paths <- nub . concat <$> mapM scratchpadRoots (Scratchpad.scratchpadSearchRoots root)
  pure (nub (mapMaybe (Scratchpad.scratchpadAgentFromPath root gizmo gadget) paths))

requireAmalgamatePush :: FilePath -> String -> String -> String -> String -> IO ()
requireAmalgamatePush root gizmo gadget agent laneRef = do
  let integration = targetRef gizmo gadget
  acceptanceText <- gitRawMaybe root ["show", integration ++ ":" ++ gadgetAcceptanceIndexPath gizmo gadget]
  case acceptanceText >>= firstStringField "required_commit" of
    Nothing -> pure ()
    Just requiredCommit -> do
      agentText <- gitRawMaybe root ["show", integration ++ ":" ++ gadgetAcceptanceAgentPath gizmo gadget agent]
      unless ((agentText >>= firstStringField "status") == Just "accepted") $
        fail
          ( agent
              ++ " has not accepted the most recent amalgamation; sync the lane and run gadget-accept-epoch"
          )
      synced <- refDescendsFrom root requiredCommit laneRef
      unless synced $
        fail
          ( "lane "
              ++ agent
              ++ " is not synchronized to "
              ++ requiredCommit
              ++ "; sync the lane before amalgamating"
          )

openGadgetAcceptanceEpoch :: FilePath -> String -> String -> [String] -> IO ()
openGadgetAcceptanceEpoch root gizmo gadget acceptedAgents = do
  let integration = targetRef gizmo gadget
      indexPath = gadgetAcceptanceIndexPath gizmo gadget
  requiredCommit <- commitOf root integration
  oldIndex <- gitRawMaybe root ["show", integration ++ ":" ++ indexPath]
  now <- nowIso
  let nextEpoch = maybe 1 ((+ 1) . parseNat) (oldIndex >>= firstNumberField "current_epoch")
  w <- worktree root ("acceptance" </> "gadget-" ++ gizmo ++ "-" ++ gadget) integration
  writeAcceptanceIndex w gizmo gadget nextEpoch requiredCommit now
  roster <- readRoster root
  forM_ roster $ \agent ->
    writeAcceptanceAgent w gizmo gadget agent nextEpoch requiredCommit now (agent `elem` acceptedAgents)
  git_ w ["add", "-A"]
  diff <- git w ["diff", "--cached", "--name-status"]
  unless (null diff) $ do
    git_ w ["-c", "user.name=Forks", "-c", "user.email=forks@local", "commit", "-q", "-m", "Open amalgamation acceptance epoch " ++ show nextEpoch ++ " for " ++ gizmo ++ "/" ++ gadget]
    git_ w ["push", "-q", "origin", "HEAD:refs/heads/" ++ integrationBranch gizmo gadget]
  removeWorktree root w

writeAcceptanceIndex :: FilePath -> String -> String -> Int -> String -> String -> IO ()
writeAcceptanceIndex root gizmo gadget epochNo requiredCommit createdAt = do
  let path = root </> pathFromGit (gadgetAcceptanceIndexPath gizmo gadget)
  createDirectoryIfMissing True (takeDirectory path)
  RW.writeFileTextAs path $
    encodeJsonPretty
      ( obj
          [ ("format", JString "LS_FORK_ACCEPTANCE_INDEX_V1"),
            ("gizmo", JString gizmo),
            ("gadget", JString gadget),
            ("current_epoch", JNumber (show epochNo)),
            ("required_commit", JString requiredCommit),
            ("created_at", JString createdAt)
          ]
      )
      ++ "\n"

writeAcceptanceAgent :: FilePath -> String -> String -> String -> Int -> String -> String -> Bool -> IO ()
writeAcceptanceAgent root gizmo gadget agent epochNo requiredCommit now isAccepted = do
  let path = root </> pathFromGit (gadgetAcceptanceAgentPath gizmo gadget agent)
      status = if isAccepted then "accepted" else "pending"
      acceptedAt = if isAccepted then now else ""
  createDirectoryIfMissing True (takeDirectory path)
  RW.writeFileTextAs path $
    encodeJsonPretty
      ( obj
          [ ("format", JString "LS_FORK_AGENT_ACCEPTANCE_V1"),
            ("gizmo", JString gizmo),
            ("gadget", JString gadget),
            ("agent", JString agent),
            ("epoch", JNumber (show epochNo)),
            ("required_commit", JString requiredCommit),
            ("status", JString status),
            ("accepted_at", JString acceptedAt)
          ]
      )
      ++ "\n"

-- | Feed a patch to git as bytes and report whether it applied.
--
-- The patch goes in over stdin, and a stdin handle is text mode on Windows, so
-- the process library rewrote every LF in the patch body as CRLF on the way
-- through. git then saw a carriage return at the end of each line, reported
-- trailing whitespace, and produced content differing from the byte-correct
-- copy already on the target -- so a three-way merge conflicted over files
-- nobody had edited, and the amalgamation was refused as needing manual
-- reconciliation. A patch is a byte format; translating it is corrupting it.
tryGitApply :: FilePath -> String -> IO Bool
tryGitApply = gitApplyWith ["apply", "--ignore-whitespace", "--3way", "--binary", "-"]

gitApplyWith :: [String] -> FilePath -> String -> IO Bool
gitApplyWith arguments root patch = do
  let cp = Cmd.pipeAll (Cmd.inDirectory root (Cmd.proc "git" arguments))
  (mIn, mOut, mErr, ph) <- Cmd.createProcess cp
  case (mIn, mOut, mErr) of
    (Just hin, Just hout, Just herr) -> do
      -- Drain both output pipes while the patch is being written. Reading them
      -- sequentially after stdin is closed deadlocks when git fills stderr and
      -- stops consuming a large patch: the parent is blocked writing stdin and
      -- git is blocked waiting for the parent to read diagnostics.
      outResult <- newEmptyMVar
      errResult <- newEmptyMVar
      _ <- forkIO (try (RW.hGetContentsStrict hout) >>= putMVar outResult)
      _ <- forkIO (try (RW.hGetContentsStrict herr) >>= putMVar errResult)
      writeResult <-
        (try (RW.prepareHandle hin >> RW.hPutStrText hin patch) :: IO (Either SomeException ()))
          `finally` RW.hClose hin
      code <- Cmd.waitForProcess ph
      out <- takeMVar outResult :: IO (Either SomeException String)
      err <- takeMVar errResult :: IO (Either SomeException String)
      either throwIO pure writeResult
      either throwIO pure out
      either throwIO pure err
      pure (code == ExitSuccess)
    _ -> do
      code <- Cmd.waitForProcess ph
      pure (code == ExitSuccess)

saveGadgetSubmission :: FilePath -> String -> String -> String -> String -> String -> String -> IO ()
saveGadgetSubmission root gizmo gadget agent patch source base = do
  let dir = root </> forksDir </> "gadget-submissions"
      stem = gizmo ++ "_" ++ gadget ++ "_" ++ agent
  createDirectoryIfMissing True dir
  -- writeRaw, never writeFileTextAs. This patch is the only copy of the agent's
  -- work once the lane is force-aligned below, and a diff is a byte artefact:
  -- a hunk touching a CRLF file carries a trailing CR on its context lines, and
  -- normalising those away leaves a stray blank line that git rejects as a
  -- corrupt patch. Losing the capture loses the submission.
  RW.writeRaw (dir </> stem ++ ".patch") patch
  now <- nowIso
  RW.writeFileTextAs
    (dir </> stem ++ ".json")
    ( encodeJsonPretty
        ( obj
            [ ("format", JString "LS_GADGET_CAPTURED_SUBMISSION_V1"),
              ("gizmo", JString gizmo),
              ("gadget", JString gadget),
              ("agent", JString agent),
              ("source_commit", JString source),
              ("base_commit", JString base),
              ("patch", JString patch),
              ("created_at", JString now)
            ]
        )
        ++ "\n"
    )

amalgamateRepo :: [String] -> IO ()
amalgamateRepo argv = do
  root <- getCurrentDirectory
  fetchOrigin root
  let verifyCmd = option "--verify-command" argv
  roster <- readRoster root
  forM_ (parseAgents roster argv) $ \agent -> do
    let branch = repoAgentBranch agent
        laneRef = "origin/" ++ branch
    exists <- refExists root laneRef
    when exists $ do
      applyReplayLedgers root agent laneRef verifyCmd
      fetchOrigin root
      exists2 <- refExists root laneRef
      when exists2 $ do
        mainOid <- commitOf root mainRef
        laneOid <- commitOf root laneRef
        when (mainOid /= laneOid) $ do
          base <- git root ["merge-base", mainRef, laneRef]
          patch <- normalizeLf . fromMaybe "" <$> gitRawMaybe root ["diff", "--binary", base, laneRef]
          unless (null patch) $ do
            forceAlign root branch mainRef
            w <- worktree root ("amalgamate-all" </> "repo-" ++ agent) mainRef
            ok <- tryGitApply w patch
            unless ok $ do
              removeWorktree root w
              fail ("captured submission for " ++ agent ++ " requires manual edit before replay")
            maybe (pure ()) (runShell w) verifyCmd
            git_ w ["add", "-A"]
            diff <- git w ["diff", "--cached", "--name-status"]
            unless (null diff) $
              git_ w ["-c", "user.name=Forks", "-c", "user.email=forks@local", "commit", "-q", "-m", "Amalgamate repository lane " ++ agent]
            git_ w ["push", "-q", "origin", "HEAD:refs/heads/main"]
            removeWorktree root w
            fetchOrigin root
  roster <- readRoster root
  forM_ (parseAgents roster argv) $ \agent -> forceAlign root (repoAgentBranch agent) mainRef
  RW.putStrLn "amalgamate-all complete"

applyReplayLedgers :: FilePath -> String -> String -> Maybe String -> IO ()
applyReplayLedgers root _agent laneRef verifyCmd = do
  paths <- ledgerPaths root laneRef
  forM_ paths $ \lp -> do
    ledgerText <- gitRaw root ["show", laneRef ++ ":" ++ lp]
    let payloads = extractStringFields "payload_path" ledgerText
    unless (null payloads) $ do
      w <- worktree root ("replay-sync" </> safeToken laneRef) mainRef
      forM_ payloads $ \p -> do
        -- A ledger entry whose payload blob is not on the lane is skipped, not
        -- fatal. The ledger is an append-only history and an entry can outlive
        -- its blob -- one such entry from an earlier agent aborted every
        -- amalgamation in the collection, because a single unreadable payload
        -- took down the whole replay rather than the one entry it belongs to.
        payloadText <- gitRawMaybe root ["show", laneRef ++ ":" ++ p]
        case payloadText of
          Nothing ->
            RW.putStrLn ("replay: skipping ledger entry with no payload on " ++ laneRef ++ ": " ++ p)
          Just text -> do
            applyExtractedPayload w text
            copyJsonFromRef root laneRef p w p
            copyJsonFromRef root laneRef lp w lp
      maybe (pure ()) (runShell w) verifyCmd
      git_ w ["add", "-A"]
      diff <- git w ["diff", "--cached", "--name-status"]
      unless (null diff) $
        git_ w ["-c", "user.name=Forks", "-c", "user.email=forks@local", "commit", "-q", "-m", "Replay ledger history"]
      git_ w ["push", "-q", "origin", "HEAD:refs/heads/main"]
      removeWorktree root w
      fetchOrigin root

copyJsonFromRef :: FilePath -> String -> FilePath -> FilePath -> FilePath -> IO ()
copyJsonFromRef root ref srcPath w dstPath = do
  txt <- gitRaw root ["show", ref ++ ":" ++ srcPath]
  let dst = w </> pathFromGit dstPath
  createDirectoryIfMissing True (takeDirectory dst)
  -- Copy the bytes, not the text. This ledger is being reproduced on the
  -- target while the lane keeps its own copy, and amalgamation then replays
  -- the lane diff on top. Rewriting the line endings here makes two files with
  -- identical content differ in bytes, so that replay hits a three-way
  -- conflict on a file nobody edited, and the whole amalgamation is refused.
  --
  -- writeRaw, not writeFileTextAs: the latter normalises and then reimposes the
  -- extension's form, which is exactly the rewrite this comment forbids.
  RW.writeRaw dst txt

-- JSON patch / replay ledger

applyPayload :: FilePath -> J -> IO ()
applyPayload root payload = forM_ (arrayAt "files" payload) $ \item -> do
  let p = cleanRelPath (stringAt "path" item)
      target = root </> pathFromGit p
  case stringAt "op" item of
    "upsert" -> do
      createDirectoryIfMissing True (takeDirectory target)
      let content = stringAt "content" item
          (crlf, lf) = RW.countEndings content
      -- A payload's bytes are authoritative and are written exactly: a patch is
      -- allowed to land a file that is deliberately CRLF, and the contract
      -- scenario "JSON payload preserves CRLF bytes" asserts precisely that.
      -- Normalising here through writeFileTextAs would take it away.
      --
      -- What is refused is content that is part CRLF and part LF, because nobody
      -- means that. It is what an agent produces when it replaces a few lines of
      -- a CRLF file with LF ones and sends the whole file back, and it is how a
      -- batch script came to hold five bare LF lines among fifty-one CRLF ones.
      when
        (crlf > 0 && lf > 0)
        ( fail
            ( "patch file has mixed line endings ("
                ++ show crlf
                ++ " CRLF, "
                ++ show lf
                ++ " LF): "
                ++ p
                ++ "; send the file in one form"
            )
        )
      -- writeRaw, not writeFileTextAs: the handle is UTF-8//ROUNDTRIP with no
      -- newline translation, so the payload's characters reach disk exactly as
      -- sent. writeFileTextAs would normalise and then reimpose the extension's
      -- form, which is right for a file this collection generates and wrong for
      -- one an author handed us.
      RW.writeRaw target content
    -- Tolerate an already-absent target. A delete states the end result the
    -- payload wants -- the file gone -- and replaying a ledger over a tree that
    -- has since dropped or renamed that path is ordinary, not a fault. Throwing
    -- here aborted an entire amalgamation because one historical entry deleted a
    -- fixture that had since been renamed.
    "delete" -> do
      present <- doesFileExist target
      when present (removeFile target)
    op -> fail ("unsupported file op: " ++ op)

applyExtractedPayload :: FilePath -> String -> IO ()
applyExtractedPayload root payloadText =
  case lookupKey "payload" (parseJson payloadText) of
    Just payload -> applyPayload root payload
    Nothing -> fail "replay payload missing payload object"

appendLedger :: FilePath -> FilePath -> String -> J -> String -> IO ()
appendLedger root ledgerPath agent payload target = do
  now <- nowIso
  let digest = pseudoDigest (encodeJsonCompact payload)
      payloadPath = payloadRelpath digest
      fullPayloadPath = root </> pathFromGit payloadPath
      fullLedgerPath = root </> pathFromGit ledgerPath
  createDirectoryIfMissing True (takeDirectory fullPayloadPath)
  RW.writeFileReplace fullPayloadPath $
    encodeJsonPretty
      ( obj
          [ ("format", JString "LS_FORK_REPLAY_PAYLOAD_V1"),
            ("json_patch_sha256", JString digest),
            ("created_at", JString now),
            ("payload", payload)
          ]
      )
      ++ "\n"
  old <- doesFileExist fullLedgerPath >>= \case
    True -> parseJsonFile fullLedgerPath
    False -> pure (obj [])
  let oldEntries = arrayAt "entries" old
      seqNo = length oldEntries + 1
      entry =
        obj
          [ ("format", JString "LS_FORK_REPLAY_LEDGER_ENTRY_V1"),
            ("sequence", JNumber (show seqNo)),
            ("agent", JString agent),
            ("target", obj [("kind", JString "ref"), ("target_ref", JString target)]),
            ("title", JString (fromMaybe "" (stringMaybe "title" payload))),
            ("json_patch_sha256", JString digest),
            ("payload_path", JString payloadPath),
            ("file_count", JNumber (show (length (arrayAt "files" payload)))),
            ("target_ref_at_capture", JString target),
            ("created_at", JString now)
          ]
      ledger =
        obj
          [ ("format", JString "LS_FORK_REPLAY_LEDGER_V1"),
            ("agent", JString agent),
            ("target", obj [("kind", JString "ref"), ("target_ref", JString target)]),
            ("created_at", JString now),
            ("updated_at", JString now),
            ("next_sequence", JNumber (show (seqNo + 1))),
            ("entries", JArray (oldEntries ++ [entry]))
          ]
  createDirectoryIfMissing True (takeDirectory fullLedgerPath)
  -- Strict read above + replace write: avoid Windows "resource busy" on same path.
  retryBusy 12 $ RW.writeFileReplace fullLedgerPath (encodeJsonPretty ledger ++ "\n")



retryBusy :: Int -> IO a -> IO a
retryBusy n act =
  act `catch` \(e :: IOError) ->
    if n > 0 && (isAlreadyInUseError e || isPermissionError e)
      then threadDelay 50000 >> retryBusy (n - 1) act
      else throwIO e

payloadRelpath :: String -> FilePath
payloadRelpath digest =
  let prefix = take 2 digest
   in "forks/replay-ledger/payloads/" ++ prefix ++ "/" ++ digest ++ ".json"

pseudoDigest :: String -> String
pseudoDigest s = take 64 (concatMap (`pad` "") (iterate step seed))
  where
    seed = foldl (\h c -> (h * 16777619 + ord c) `mod` 4294967291) 2166136261 s
    step x = (1103515245 * x + 12345) `mod` 2147483647
    pad n _ = let h = showHex n in replicate (8 - length h) '0' ++ h

showHex :: Int -> String
showHex 0 = "0"
showHex n = reverse (go n)
  where
    digits = "0123456789abcdef"
    go 0 = []
    go x = digits !! (x `mod` 16) : go (x `div` 16)

-- JSON parser and writer

parseJsonFile :: FilePath -> IO J
parseJsonFile p = parseJson <$> RW.readFileStrict p

jsonAtRef :: FilePath -> String -> FilePath -> IO J
jsonAtRef root ref p = do
  txt <- git root ["show", ref ++ ":" ++ p]
  pure (parseJson txt)

jsonAtRefMaybe :: FilePath -> String -> FilePath -> IO (Maybe J)
jsonAtRefMaybe root ref p = do
  r <- gitMaybe root ["show", ref ++ ":" ++ p]
  pure (parseJson <$> r)

parseJson :: String -> J
parseJson s =
  case parseValue (dropWs s) of
    Just (v, rest) | all isSpace rest -> v
    Just (_, rest) -> error ("invalid JSON tail near: " ++ take 200 rest)
    _ -> error ("invalid JSON near: " ++ take 200 s)

parseValue :: String -> Maybe (J, String)
parseValue s = case dropWs s of
  ('{' : rest) -> parseObject M.empty (dropWs rest)
  ('[' : rest) -> parseArray [] (dropWs rest)
  -- Must parse from the whitespace-stripped view: pretty JSON has a space after ':'.
  s'@('"' : _) -> parseString s'
  ('t' : 'r' : 'u' : 'e' : rest) -> Just (JBool True, rest)
  ('f' : 'a' : 'l' : 's' : 'e' : rest) -> Just (JBool False, rest)
  ('n' : 'u' : 'l' : 'l' : rest) -> Just (JNull, rest)
  xs -> parseNumber xs

parseObject :: Obj -> String -> Maybe (J, String)
parseObject m ('}' : rest) = Just (JObject m, rest)
parseObject m s = do
  (JString k, r1) <- parseString s
  let r2 = dropWs r1
  case r2 of
    (':' : r3) -> do
      (v, r4) <- parseValue r3
      case dropWs r4 of
        (',' : r5) -> parseObject (M.insert k v m) (dropWs r5)
        ('}' : r5) -> Just (JObject (M.insert k v m), r5)
        _ -> Nothing
    _ -> Nothing

parseArray :: [J] -> String -> Maybe (J, String)
parseArray xs (']' : rest) = Just (JArray (reverse xs), rest)
parseArray xs s = do
  (v, r1) <- parseValue s
  case dropWs r1 of
    (',' : r2) -> parseArray (v : xs) (dropWs r2)
    (']' : r2) -> Just (JArray (reverse (v : xs)), r2)
    _ -> Nothing

parseString :: String -> Maybe (J, String)
parseString ('"' : rest) = go [] rest
  where
    go acc ('"' : xs) = Just (JString (reverse acc), xs)
    go acc ('\\' : '"' : xs) = go ('"' : acc) xs
    go acc ('\\' : '\\' : xs) = go ('\\' : acc) xs
    go acc ('\\' : '/' : xs) = go ('/' : acc) xs
    go acc ('\\' : 'b' : xs) = go ('\b' : acc) xs
    go acc ('\\' : 'f' : xs) = go ('\f' : acc) xs
    go acc ('\\' : 'n' : xs) = go ('\n' : acc) xs
    go acc ('\\' : 'r' : xs) = go ('\r' : acc) xs
    go acc ('\\' : 't' : xs) = go ('\t' : acc) xs
    go acc ('\\' : 'u' : a : b : c : d : xs)
      | all isHex [a, b, c, d] = go ('?' : acc) xs
    go acc (x : xs) = go (x : acc) xs
    go _ [] = Nothing
parseString _ = Nothing

isHex :: Char -> Bool
isHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

parseNumber :: String -> Maybe (J, String)
parseNumber s =
  let (n, rest) = span (\c -> c == '-' || c == '+' || c == '.' || c == 'e' || c == 'E' || (c >= '0' && c <= '9')) s
   in if null n then Nothing else Just (JNumber n, rest)

dropWs :: String -> String
dropWs = dropWhile isSpace

encodeJsonCompact :: J -> String
encodeJsonCompact = encodeJson 0 False

encodeJsonPretty :: J -> String
encodeJsonPretty = encodeJson 0 True

encodeJson :: Int -> Bool -> J -> String
encodeJson _ _ JNull = "null"
encodeJson _ _ (JBool b) = if b then "true" else "false"
encodeJson _ _ (JNumber n) = n
encodeJson _ _ (JString s) = quote s
encodeJson i pretty (JArray xs)
  | null xs = "[]"
  | pretty = "[\n" ++ intercalate ",\n" [replicate (i + 2) ' ' ++ encodeJson (i + 2) pretty x | x <- xs] ++ "\n" ++ replicate i ' ' ++ "]"
  | otherwise = "[" ++ intercalate "," (map (encodeJson i pretty) xs) ++ "]"
encodeJson i pretty (JObject m)
  | M.null m = "{}"
  | pretty =
      "{\n"
        ++ intercalate
          ",\n"
          [replicate (i + 2) ' ' ++ quote k ++ ": " ++ encodeJson (i + 2) pretty v | (k, v) <- M.toList m]
        ++ "\n"
        ++ replicate i ' '
        ++ "}"
  | otherwise = "{" ++ intercalate "," [quote k ++ ":" ++ encodeJson i pretty v | (k, v) <- M.toList m] ++ "}"

quote :: String -> String
quote s = "\"" ++ concatMap esc s ++ "\""
  where
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc c = [c]

obj :: [(String, J)] -> J
obj = JObject . M.fromList

lookupKey :: String -> J -> Maybe J
lookupKey k (JObject m) = M.lookup k m
lookupKey _ _ = Nothing

arrayAt :: String -> J -> [J]
arrayAt k j = case lookupKey k j of
  Just (JArray xs) -> xs
  _ -> []

stringAt :: String -> J -> String
stringAt k j = fromMaybe "" (stringMaybe k j)

stringMaybe :: String -> J -> Maybe String
stringMaybe k j = case lookupKey k j of
  Just (JString s) -> Just s
  Just (JNumber n) -> Just n
  _ -> Nothing

parseNat :: String -> Int
parseNat s = case reads s of
  [(n, "")] -> n
  _ -> 0

firstStringField :: String -> String -> Maybe String
firstStringField key text = case extractStringFields key text of
  value : _ -> Just value
  [] -> Nothing

firstNumberField :: String -> String -> Maybe String
firstNumberField key text = case extractNumberFields key text of
  value : _ -> Just value
  [] -> Nothing

extractNumberFields :: String -> String -> [String]
extractNumberFields key text = go text
  where
    needle = quote key
    go [] = []
    go s =
      case dropUntilPrefix needle s of
        Nothing -> []
        Just rest ->
          case dropWs rest of
            (':' : afterColon) ->
              case parseNumber (dropWs afterColon) of
                Just (JNumber value, tailText) -> value : go tailText
                _ -> go afterColon
            (_ : xs) -> go xs
            [] -> []

extractStringFields :: String -> String -> [String]
extractStringFields key text = go text
  where
    needle = quote key
    go [] = []
    go s =
      case dropUntilPrefix needle s of
        Nothing -> []
        Just rest ->
          case dropWs rest of
            (':' : afterColon) ->
              case parseString (dropWs afterColon) of
                Just (JString value, tailText) -> value : go tailText
                _ -> go afterColon
            (_ : xs) -> go xs
            [] -> []

dropUntilPrefix :: String -> String -> Maybe String
dropUntilPrefix prefix s
  | prefix `isPrefixOf` s = Just (drop (length prefix) s)
  | null s = Nothing
  | otherwise = dropUntilPrefix prefix (tail s)

-- Misc

nowIso :: IO String
nowIso = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> getCurrentTime


linesNorm :: String -> [String]
linesNorm = filter (not . null) . lines . map (\c -> if c == '\r' then '\n' else c)

normalizeLf :: String -> String
normalizeLf [] = []
normalizeLf ('\r' : '\n' : xs) = '\n' : normalizeLf xs
normalizeLf ('\r' : xs) = '\n' : normalizeLf xs
normalizeLf (x : xs) = x : normalizeLf xs

pathFromGit :: FilePath -> FilePath
pathFromGit = foldr1 (</>) . splitSlash

splitSlash :: String -> [String]
splitSlash s = case break (== '/') s of
  (a, '/' : b) -> a : splitSlash b
  (a, _) -> [a]

cleanRelPath :: String -> String
cleanRelPath p
  | null p || "/" `isPrefixOf` p || "\\" `isPrefixOf` p || ':' `elem` p || any (`elem` ["", ".", ".."]) (splitSlash (map slash p)) = error ("unsafe path: " ++ p)
  | otherwise = map slash p
  where
    slash '\\' = '/'
    slash c = c

safeToken :: String -> String
safeToken = map (\c -> if isAlphaNum c then c else '_')

-- GitHub / remote lane sync (origin may be a bare local repo or github.com URL).

githubRemoteConfigRel :: FilePath
githubRemoteConfigRel = forksDir </> "github-remote.txt"

githubRemoteSet :: String -> IO ()
githubRemoteSet url = do
  root <- getCurrentDirectory
  let trimmed = dropWhileEnd isSpace (dropWhile isSpace url)
  when (null trimmed) (fail "github-remote-set expects a non-empty remote URL")
  createDirectoryIfMissing True (root </> forksDir)
  RW.writeFileTextAs (root </> githubRemoteConfigRel) (trimmed ++ "\n")
  ensureOriginRemote root trimmed
  ensureBareOriginHead trimmed

githubPush :: IO ()
githubPush = do
  root <- getCurrentDirectory
  url <- resolveGithubRemote root
  ensureOriginRemote root url
  git_ root ["push", "-q", "--prune", "--all", "origin"]
  ensureBareOriginHead url

githubPull :: IO ()
githubPull = do
  root <- getCurrentDirectory
  url <- resolveGithubRemote root
  ensureOriginRemote root url
  fetchOrigin root
  git_ root ["merge", "-q", "--ff-only", "origin/main"]

resolveGithubRemote :: FilePath -> IO String
resolveGithubRemote root = do
  env <- getEnvironment
  case lookup "FORKS_GITHUB_URL" env of
    Just url | not (null (trim url)) -> pure (trim url)
    _ -> do
      let path = root </> githubRemoteConfigRel
      exists <- doesFileExist path
      if exists
        then trim <$> RW.readFileStrict path
        else git root ["remote", "get-url", "origin"]

ensureOriginRemote :: FilePath -> String -> IO ()
ensureOriginRemote root url = do
  (code, _, _) <-
    Cmd.captureIn (Just root) "git" ["remote", "get-url", "origin"]
  case code of
    ExitSuccess -> git_ root ["remote", "set-url", "origin", url]
    _ -> git_ root ["remote", "add", "origin", url]

ensureBareOriginHead :: String -> IO ()
ensureBareOriginHead url
  | "://" `isInfixOf` url = pure ()
  | otherwise =
      git_ url ["symbolic-ref", "HEAD", "refs/heads/main"]
        `catch` \(_ :: SomeException) -> pure ()
