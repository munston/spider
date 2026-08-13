-- | Programmatic runtime helpers for LS_FORK_ACCELERATOR_V1 state.
-- Clients (e.g. gremlins firm workflows) use this instead of reimplementing
-- slot/attempt/accept/advance. Does not land repository patches.
--
-- Phase D: multi-agent firm tracks, path-collision summary, n+1/n+2 cadence packets.
module Accelerator.Runtime where

import Accelerator
import Accelerator.DexterPlan
import Data.List
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

-- | Build durable accelerator state from a linear plan (1-based slots).
linearStateFromSpec :: LinearPlanSpec -> String -> State
linearStateFromSpec spec now =
  let stepCount = max 1 (length (planSteps spec))
      agents = effectiveAgents spec
      multi = length agents > 1
      base =
        makeState
          now
          (planGizmo spec)
          (planGadget spec)
          (planName spec)
          agents
          stepCount
          (planGlobalObjective spec)
      steps = planSteps spec ++ repeat ""
      filled =
        zipWith
          (fillSlot spec)
          (stateSlots base)
          (take stepCount steps)
      cadenceRules =
        [ "Cadence: implement slot n; keep complete plan for n+1; keep n+2 lookahead.",
          if multi
            then "Multi-agent: distinct owned_paths per track; resolve collisions before land."
            else "Single-agent linear bounty track."
        ]
   in base
        { stateSlots = map (applyThreeStageCadenceSlot (planSteps spec)) filled,
          stateRules = planRules spec ++ cadenceRules ++ stateRules base,
          stateCursorSlot = 1
        }

fillSlot :: LinearPlanSpec -> Slot -> String -> Slot
fillSlot spec slot step =
  slot
    { slotObjective = step,
      slotStatus = "open",
      slotAgents =
        [ (name, seedCell spec (slotIndex slot) step name cell)
          | (name, cell) <- slotAgents slot
        ]
    }

seedCell :: LinearPlanSpec -> Int -> String -> String -> AgentCell -> AgentCell
seedCell spec oneBasedSlot step agent cell =
  cell
    { cellResponsibility = step,
      cellOwnedPaths = ownedPathsForAgent spec agent,
      cellPatchGoal = step,
      cellPlan = cadencePlanText spec oneBasedSlot,
      cellLookahead = cadenceLookaheadText spec oneBasedSlot,
      cellNotes =
        "seeded from Accelerator.Runtime linear plan; agent="
          ++ agent
          ++ "; cadence n/n+1/n+2",
      cellAttempts = [],
      cellAccepted = JNull
    }

-- | Refresh n+1 plan and n+2 lookahead on every agent cell from slot objectives.
applyThreeStageCadence :: State -> State
applyThreeStageCadence st =
  let steps = map slotObjective (sortOn slotIndex (stateSlots st))
   in st {stateSlots = map (applyThreeStageCadenceSlot steps) (stateSlots st)}

applyThreeStageCadenceSlot :: [String] -> Slot -> Slot
applyThreeStageCadenceSlot steps slot =
  let ix = slotIndex slot
      planText =
        if ix < length steps
          then "n+1 plan for next slot: " ++ steps !! ix
          else "n+1 plan: no further slot; prepare land evidence and stop conditions."
      lookText =
        if ix + 1 < length steps
          then "n+2 lookahead: " ++ steps !! (ix + 1) ++ ". Name blockers, deps, and stop conditions."
          else "n+2 lookahead: terminal after next; residual risk and stop conditions."
   in slot
        { slotAgents =
            [ (name, cell {cellPlan = planText, cellLookahead = lookText})
              | (name, cell) <- slotAgents slot
            ]
        }

statePathUnder :: FilePath -> String -> String -> String -> FilePath
statePathUnder root gizmo gadget name =
  root </> "accelerators" </> gizmo </> gadget </> name ++ ".json"

writeState :: FilePath -> State -> IO ()
writeState = saveState

readStateFile :: FilePath -> IO (Either String State)
readStateFile path = do
  exists <- doesFileExist path
  if not exists
    then pure (Left ("missing accelerator state: " ++ path))
    else parseStateText <$> RW.readFileStrict path

renderStateStatus :: State -> String
renderStateStatus st =
  let base = renderStatus True st
      cols = collisionSummary st
      colBlock =
        if null cols
          then "path-collisions: none"
          else unlines ("path-collisions:" : map ("  " ++) cols)
      cadence =
        case findSlot (stateCursorSlot st) st of
          Nothing -> "cadence: cursor slot missing"
          Just slot ->
            "cadence: n="
              ++ show (slotIndex slot)
              ++ " objective="
              ++ slotObjective slot
              ++ "; agents="
              ++ intercalate "," (map fst (slotAgents slot))
   in unlines [base, cadence, colBlock]

-- | Mark agent accepted on slot (1-based index). Evidence ref stored in note/patch fields.
acceptAgentSlot :: String -> Int -> String -> String -> String -> State -> State
acceptAgentSlot agent slotIx evidenceRef note now st =
  replaceAgent
    slotIx
    agent
    ( \cell ->
        cell
          { cellAccepted =
              JObject
                [ ("created_at", JString now),
                  ("status", JString "accepted"),
                  ("patch", JString evidenceRef),
                  ("json_patch_sha256", JNull),
                  ("ledger_path", JNull),
                  ("sequence", JNull),
                  ("note", JString note)
                ]
          }
    )
    st

-- | Firm land: accept the landing agent and skip other tracks on the same slot
-- so linear bounty workflows can advanceWhenReady with a single land.
acceptFirmSlotLand :: String -> Int -> String -> String -> String -> State -> State
acceptFirmSlotLand agent slotIx evidenceRef note now st =
  case findSlot slotIx st of
    Nothing -> acceptAgentSlot agent slotIx evidenceRef note now st
    Just slot ->
      let names = map fst (slotAgents slot)
          withAccept = acceptAgentSlot agent slotIx evidenceRef note now st
       in foldl
            ( \s name ->
                if name == agent
                  then s
                  else
                    replaceAgent
                      slotIx
                      name
                      ( \cell ->
                          cell
                            { cellAccepted =
                                JObject
                                  [ ("created_at", JString now),
                                    ("status", JString "skipped"),
                                    ("patch", JNull),
                                    ("json_patch_sha256", JNull),
                                    ("ledger_path", JNull),
                                    ("sequence", JNull),
                                    ("note", JString ("skipped after firm land by " ++ agent))
                                  ]
                            }
                      )
                      s
            )
            withAccept
            names

recordFailedAttempt :: String -> Int -> String -> String -> String -> String -> State -> State
recordFailedAttempt agent slotIx status evidenceRef note now st =
  replaceAgent
    slotIx
    agent
    ( \cell ->
        cell
          { cellAttempts =
              cellAttempts cell
                ++ [ JObject
                       [ ("created_at", JString now),
                         ("status", JString status),
                         ("patch", JString evidenceRef),
                         ("json_patch_sha256", JNull),
                         ("verification", JNull),
                         ("error", JString note),
                         ("note", JString note)
                       ]
                   ]
          }
    )
    st

-- | Advance cursor when current slot is ready (all agents accepted/skipped).
-- Refreshes n+1/n+2 cadence text after a successful advance.
advanceWhenReady :: State -> (State, Bool)
advanceWhenReady st =
  case findSlot (stateCursorSlot st) st of
    Nothing -> (st, False)
    Just slot
      | not (slotReady slot) -> (st, False)
      | stateCursorSlot st > length (stateSlots st) -> (st, False)
      | otherwise ->
          let next =
                replaceSlot
                  (stateCursorSlot st)
                  (\s -> s {slotStatus = "complete"})
                  st {stateCursorSlot = stateCursorSlot st + 1}
              refreshed = applyThreeStageCadence next
           in (refreshed, True)

-- | Human-readable path collisions across all slots (path -> agents).
collisionSummary :: State -> [String]
collisionSummary st =
  [ "slot "
      ++ show (slotIndex slot)
      ++ ": "
      ++ path
      ++ " -> "
      ++ intercalate ", " agents
    | slot <- stateSlots st,
      (path, agents) <- detectPathCollisions slot
  ]

collisionsAtCursor :: State -> [(String, [String])]
collisionsAtCursor st =
  case findSlot (stateCursorSlot st) st of
    Nothing -> []
    Just slot -> detectPathCollisions slot

-- | Working packet for an assignee: slot n + n+1 plan + n+2 lookahead + collisions.
renderCadencePacket :: State -> String -> String
renderCadencePacket st agent =
  let cursor = stateCursorSlot st
      multi = length (stateAgents st) > 1
      slotBits =
        case findSlot cursor st of
          Nothing -> ["cursor-slot: " ++ show cursor ++ " (missing)"]
          Just slot ->
            case lookup agent (slotAgents slot) of
              Nothing ->
                [ "cursor-slot: " ++ show cursor,
                  "agent: " ++ agent ++ " (not on this slot track)",
                  "slot-objective: " ++ slotObjective slot,
                  "tracks: " ++ intercalate ", " (map fst (slotAgents slot))
                ]
              Just cell ->
                [ "cursor-slot: " ++ show cursor ++ " (n)",
                  "agent: " ++ agent,
                  "slot-objective (n): " ++ slotObjective slot,
                  "responsibility: " ++ cellResponsibility cell,
                  "owned-paths: " ++ intercalate ", " (cellOwnedPaths cell),
                  "patch-goal: " ++ cellPatchGoal cell,
                  "plan (n+1): " ++ cellPlan cell,
                  "lookahead (n+2): " ++ cellLookahead cell,
                  "attempts: " ++ show (length (cellAttempts cell)),
                  "accepted: " ++ acceptedStatus cell
                ]
      nextBits =
        case findSlot (cursor + 1) st of
          Just s -> ["next-slot-objective (n+1 source): " ++ slotObjective s]
          Nothing -> ["next-slot-objective (n+1 source): (none)"]
      lookBits =
        case findSlot (cursor + 2) st of
          Just s -> ["lookahead-slot-objective (n+2 source): " ++ slotObjective s]
          Nothing -> ["lookahead-slot-objective (n+2 source): (none)"]
      cols = collisionsAtCursor st
      colBits =
        if null cols
          then ["path-collisions-at-cursor: none"]
          else
            "path-collisions-at-cursor:"
              : [ "  " ++ path ++ " -> " ++ intercalate ", " agents
                  | (path, agents) <- cols
                ]
   in unlines $
        [ "=== accelerator cadence packet ===",
          "format: LS_FORK_ACCELERATOR_V1",
          "name: " ++ stateName st,
          "mode: " ++ if multi then "multi-agent" else "single-agent",
          "agents: " ++ intercalate ", " (stateAgents st),
          "global-objective: " ++ stateGlobalObjective st
        ]
          ++ slotBits
          ++ nextBits
          ++ lookBits
          ++ colBits
          ++ [ "Only act on owned_paths. Coordinate collisions before land.",
               "=== end cadence packet ==="
             ]
