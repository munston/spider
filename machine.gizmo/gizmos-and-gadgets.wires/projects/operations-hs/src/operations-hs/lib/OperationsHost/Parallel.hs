{-# LANGUAGE ScopedTypeVariables #-}

-- | Where the accelerator's parallel plan meets landing and the callsign channel.
--
-- The accelerator already models parallel work: numbered slots, one cell per
-- agent, each cell owning a disjoint set of paths, with n+1 plans and n+2
-- lookahead. Its own notes say to "coordinate on path collisions before
-- landing" and to "resolve collisions before land". Nothing enforced that,
-- because the accelerator deliberately does not land patches and landing did
-- not know the accelerator existed. An agent could land straight through
-- another agent's owned paths and the first anyone knew of it was a conflict
-- during amalgamation.
--
-- This module is the missing edge. It answers two questions at landing time:
-- whose paths does this patch touch, and does the plan say they are someone
-- else's. The answers go onto the callsign channel, where the other agents are
-- already listening, and into the landing result the browser uploads.
--
-- Path ownership reports rather than refuses. Replay ordering is different:
-- an explicit Accelerator predecessor is a foundation, so submission must wait
-- until that predecessor is accepted or skipped.
module OperationsHost.Parallel where

import qualified Accelerator
import Control.Exception
import Data.List
import Data.Maybe
import OperationsHost.Base
import System.Directory
import System.FilePath

-- | A path this landing touches that the plan assigns to someone else.
data Trespass = Trespass
  { trespassPath :: String,
    trespassOwners :: [String]
  }

-- | What the plan says about a landing, if there is a plan at all.
data PlanView = PlanView
  { planName :: String,
    planSlot :: Int,
    planObjective :: String,
    planOwnPaths :: [String],
    planAgentParticipates :: Bool,
    planQueuePosition :: Int,
    planQueueAfter :: [String],
    planReplaySteps :: [String],
    planQueueBlockers :: [String],
    planQueueIssues :: [String],
    planTrespasses :: [Trespass],
    planCollisions :: [(String, [String])]
  }

-- | Paths the landing agent may touch, according to the plan.
ownedBy :: Accelerator.Slot -> String -> [String]
ownedBy slot agent =
  case lookup agent (Accelerator.slotAgents slot) of
    Nothing -> []
    Just cell -> Accelerator.cellOwnedPaths cell

-- | Paths in this patch that the plan assigns to a different agent.
--
-- Ownership is by prefix, because a cell owns a directory as readily as a file
-- and writing inside someone's directory is the collision the plan is about.
trespassesFor :: Accelerator.Slot -> String -> [String] -> [Trespass]
trespassesFor slot agent touched =
  [ Trespass path owners
    | path <- nub touched,
      let owners =
            [ other
              | (other, cell) <- Accelerator.slotAgents slot,
                other /= agent,
                any (`owns` path) (Accelerator.cellOwnedPaths cell)
            ],
      not (null owners)
  ]

owns :: String -> String -> Bool
owns owned path =
  let o = normalisePath owned
      p = normalisePath path
   in o == p || (o ++ "/") `isPrefixOf` p

normalisePath :: String -> String
normalisePath = dropWhile (== '/') . map (\c -> if c == '\\' then '/' else c) . trim

-- | Every active workflow for this gadget, not a workflow guessed from the
-- gadget name.
--
-- Accelerator names are deliberately independent of gadget names. Assuming
-- they match made a newly opened workflow invisible to landing, so ownership
-- collisions passed silently even though the plan existed. Discovery reads the
-- gadget's accelerator directory and keeps each workflow whose cursor names a
-- non-complete slot.
-- LLAMBDA-DESIGN:GOV-ACTIVE-WORKFLOWS
landingViews :: String -> String -> String -> [String] -> IO [PlanView]
-- LLAMBDA-DESIGN:GOV-AUTHORITATIVE-PLAN
landingViews gizmo gadget agent touched = do
  root <- repositoryRoot
  -- Plans govern accepted work, so read them from accepted main.  Reading the
  -- live collection made the queue supervisor see stale predecessor state
  -- after promotion because scratchpad promotion intentionally does not refresh
  -- the working tree.  That left the second agent blocked after the first had
  -- already landed.
  let directory = gitPath ("forks" </> "accelerators" </> gizmo </> gadget)
  git_ root ["fetch", "-q", "--prune", "origin"]
  listed <- fromMaybe "" <$> gitMaybe root ["ls-tree", "-r", "--name-only", mainRef, "--", directory]
  let paths = sort [path | path <- lines listed, takeExtension path == ".json"]
  fmap concat $ mapM (\path -> do
    body <- gitRawMaybe root ["show", mainRef ++ ":" ++ gitPath path]
    pure $ case body >>= either (const Nothing) Just . Accelerator.parseStateText of
      Nothing -> []
      Just st ->
            case Accelerator.findSlot (Accelerator.stateCursorSlot st) st of
              Nothing -> []
              Just slot
                | Accelerator.slotStatus slot `elem` ["complete", "completed", "skipped"] -> []
                | otherwise ->
                    [ PlanView
                        { planName = Accelerator.stateName st,
                          planSlot = Accelerator.slotIndex slot,
                          planObjective = Accelerator.slotObjective slot,
                          planOwnPaths = ownedBy slot agent,
                          planAgentParticipates = isJust (lookup agent (Accelerator.slotAgents slot)),
                          planQueuePosition = maybe 0 Accelerator.cellQueuePosition (lookup agent (Accelerator.slotAgents slot)),
                          planQueueAfter = Accelerator.plannedPredecessors slot agent,
                          planReplaySteps = maybe [] Accelerator.cellReplaySteps (lookup agent (Accelerator.slotAgents slot)),
                          planQueueBlockers = Accelerator.queuePredecessorBlockers slot agent,
                          planQueueIssues = Accelerator.queuePlanIssues slot,
                          planTrespasses = trespassesFor slot agent touched,
                          planCollisions = Accelerator.detectPathCollisions slot
                        }
                    ]) paths

-- | Names represented by state files in an accelerator directory.
--
-- Keeping all JSON names is the contract. The historical mock selected only
-- @<gadget>.json@, which made any independently named workflow disappear.
workflowCandidates :: [FilePath] -> [String]
workflowCandidates entries =
  sort [dropExtension entry | entry <- entries, takeExtension entry == ".json"]

gitPath :: FilePath -> FilePath
gitPath = map (\character -> if character == '\\' then '/' else character)

repositoryRoot :: IO FilePath
repositoryRoot = getCurrentDirectory >>= ascend
  where
    ascend path = do
      git <- doesDirectoryExist (path </> ".git")
      if git
        then pure path
        else do
          let parent = takeDirectory path
          if parent == path then pure path else ascend parent

-- | What the channel is told about a landing that has a plan behind it.
--
-- Written for the other agents rather than for a log: it says which slot, what
-- the slot is for, and -- when it matters -- exactly whose paths were crossed,
-- because that is the sentence someone has to act on.
announcement :: String -> String -> String -> PlanView -> String
announcement agent gizmo gadget view =
  intercalate "\n" $
    [ "agent "
        ++ agent
        ++ " landed on "
        ++ gizmo
        ++ "/"
        ++ gadget
        ++ " in slot "
        ++ show (planSlot view)
        ++ " of "
        ++ planName view
        ++ ": "
        ++ planObjective view
    ]
      ++ ( if null (planTrespasses view)
             then []
             else
               "" :
               "PATHS CROSSED -- these belong to another track in this slot:" :
               [ "  " ++ trespassPath t ++ " -> owned by " ++ intercalate ", " (trespassOwners t)
                 | t <- planTrespasses view
               ]
                 ++ ["coordinate before the next landing; the plan expects distinct owned paths."]
         )
      ++ ( if null (planCollisions view)
             then []
             else
               "" :
               "slot already has overlapping ownership:" :
               [ "  " ++ path ++ " -> " ++ intercalate ", " owners
                 | (path, owners) <- planCollisions view
               ]
         )

-- | Accelerator context attached to every Callsign replay-queue update.
queueAnnouncement :: PlanView -> String
queueAnnouncement view =
  intercalate "\n" $
    [ "accelerator: " ++ planName view ++ " slot " ++ show (planSlot view),
      "planned queue position: " ++ if planQueuePosition view <= 0 then "unplanned" else show (planQueuePosition view),
      "planned foundations: " ++ if null (planQueueAfter view) then "none" else intercalate ", " (planQueueAfter view),
      "planned replay steps: " ++ if null (planReplaySteps view) then "none" else intercalate ", " (planReplaySteps view)
    ]
      ++ ["waiting for: " ++ intercalate ", " (planQueueBlockers view) | not (null (planQueueBlockers view))]
      ++ ["queue-plan issue: " ++ issue | issue <- planQueueIssues view]

submissionBlockers :: [PlanView] -> [String]
submissionBlockers views =
  concat
    [ [ planName view ++ " slot " ++ show (planSlot view) ++ " waits for " ++ predecessor
        | predecessor <- planQueueBlockers view
      ]
        ++ [planName view ++ " slot " ++ show (planSlot view) ++ ": " ++ issue | issue <- planQueueIssues view]
      -- An active workflow still supplies ownership and collision diagnostics
      -- for outsiders.  Its replay order governs only agents named by that
      -- workflow.  Otherwise an unrelated lane can be blocked forever by an
      -- old plan in which it has no cell and therefore no way to advance.
      | view <- views,
        planAgentParticipates view
    ]

-- | Lines for the landing result, so the same warning reaches llambda.
diagnostics :: PlanView -> [String]
diagnostics view =
  [ "plan: " ++ planName view ++ " slot " ++ show (planSlot view) ++ " " ++ planObjective view
  ]
    ++ ["queue: position " ++ show (planQueuePosition view) ++ " after " ++ intercalate ", " (planQueueAfter view)]
    ++ ["queue blocker: " ++ blocker | blocker <- planQueueBlockers view]
    ++ ["queue-plan issue: " ++ issue | issue <- planQueueIssues view]
    ++ [ "trespass: " ++ trespassPath t ++ " owned by " ++ intercalate ", " (trespassOwners t)
         | t <- planTrespasses view
       ]
    ++ [ "collision: " ++ path ++ " -> " ++ intercalate ", " owners
         | (path, owners) <- planCollisions view
       ]
