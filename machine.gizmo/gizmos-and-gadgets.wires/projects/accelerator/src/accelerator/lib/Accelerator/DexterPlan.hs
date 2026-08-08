-- | Linear multi-slot plan documents in LS_FORK_ACCELERATOR_V1 form.
-- Used as Dexter @accelerate-file@ input and as the shared encoder so
-- clients (e.g. gremlins firm workflows) do not reimplement the format.
--
-- Live multi-agent control remains @Accelerator@ state (init/attempt/accept/advance).
-- This module is the *plan document* builder, not a second runtime.
--
-- Phase D: optional multi-agent firm tracks (@planAgents@), per-agent path
-- ownership, and n+1 plan / n+2 lookahead text in agent cells.
module Accelerator.DexterPlan where

import Data.Char
import Data.List

-- | Ordered slots (firm bounty / linear implementation plan).
-- Single-agent when @planAgents@ is empty (uses @planOperator@ only).
-- Multi-agent firm tracks when @planAgents@ has two or more names.
data LinearPlanSpec = LinearPlanSpec
  { planName :: String,
    planGizmo :: String,
    planGadget :: String,
    -- | Document plan version (not WorkflowPlan.planVersion; name avoids selector clash).
    planDocVersion :: Int,
    planGlobalObjective :: String,
    planOperator :: String,
    -- | Empty => single track @planOperator@. Non-empty multi-member firm roster.
    planAgents :: [String],
    planRules :: [String],
    planSteps :: [String],
    -- | Shared owned paths (may collide across agents when multi-agent).
    planOwnedPaths :: [String],
    planPowerupHints :: [String]
  }
  deriving (Eq, Show)

-- | Agents that appear on every slot track.
effectiveAgents :: LinearPlanSpec -> [String]
effectiveAgents spec =
  case filter (not . null) (nub (planAgents spec)) of
    [] -> [planOperator spec]
    agents -> agents

-- | Path ownership for one agent (track-local under multi-agent).
ownedPathsForAgent :: LinearPlanSpec -> String -> [String]
ownedPathsForAgent spec agent =
  let shared = planOwnedPaths spec
      track = "tracks/" ++ planName spec ++ "/" ++ agent
   in case effectiveAgents spec of
        [_] -> if null shared then ["src/"] else shared
        _ -> nub (track : shared)

stepAt :: LinearPlanSpec -> Int -> String
stepAt spec zeroBased =
  let steps = planSteps spec
   in if zeroBased >= 0 && zeroBased < length steps
        then steps !! zeroBased
        else ""

-- | n+1: complete plan text for the next slot (1-based current slot index).
cadencePlanText :: LinearPlanSpec -> Int -> String
cadencePlanText spec oneBasedSlot =
  let next = stepAt spec oneBasedSlot -- zero-based index == current 1-based
   in if null next
        then "No further slot; close out verification and land evidence."
        else "n+1 plan for next slot: " ++ planningInstruction (planPowerupHints spec) next

-- | n+2: lookahead two slots ahead (1-based current slot index).
cadenceLookaheadText :: LinearPlanSpec -> Int -> String
cadenceLookaheadText spec oneBasedSlot =
  let ahead = stepAt spec (oneBasedSlot + 1)
   in if null ahead
        then "n+2 lookahead: terminal after next slot; list stop conditions and residual risk."
        else "n+2 lookahead: " ++ ahead ++ ". Name blockers, deps, and stop conditions."

renderLinearPlan :: LinearPlanSpec -> String
renderLinearPlan spec =
  let agents = effectiveAgents spec
      multi = length agents > 1
   in unlines
        [ "{",
          "  \"format\": \"LS_FORK_ACCELERATOR_V1\",",
          "  \"name\": " ++ jsonString (planName spec) ++ ",",
          "  \"plan_version\": " ++ show (planDocVersion spec) ++ ",",
          "  \"gizmo\": " ++ jsonString (planGizmo spec) ++ ",",
          "  \"gadget\": " ++ jsonString (planGadget spec) ++ ",",
          "  \"global_objective\": " ++ jsonString (planGlobalObjective spec) ++ ",",
          "  \"agents\": [" ++ intercalate ", " (map jsonString agents) ++ "],",
          "  \"rules\": [" ++ intercalate ", " (map jsonString (planRules spec ++ multiRules multi)) ++ "],",
          "  \"cursor\": { \"slot\": 0 },",
          "  \"slots\": [",
          intercalate ",\n" [renderSlot spec index step | (index, step) <- zip [0 ..] (planSteps spec)],
          "  ]",
          "}"
        ]

multiRules :: Bool -> [String]
multiRules False = []
multiRules True =
  [ "Multi-agent firm tracks share slots; each agent keeps owned_paths.",
    "Coordinate on path collisions before landing; n+1 plan and n+2 lookahead required each turn."
  ]

renderSlot :: LinearPlanSpec -> Int -> String -> String
renderSlot spec index step =
  unlines
    [ "    {",
      "      \"index\": " ++ show index ++ ",",
      "      \"objective\": " ++ jsonString step ++ ",",
      "      \"status\": \"open\",",
      "      \"agents\": {",
      intercalate ",\n" [renderAgent spec (index + 1) step agent | agent <- effectiveAgents spec],
      "      }",
      "    }"
    ]

renderAgent :: LinearPlanSpec -> Int -> String -> String -> String
renderAgent spec stepIndex step agent =
  let paths = ownedPathsForAgent spec agent
      oneBased = stepIndex
   in unlines
        [ "        " ++ jsonString agent ++ ": {",
          "          \"accepted\": false,",
          "          \"stage_id\": " ++ jsonString ("stage-" ++ show stepIndex) ++ ",",
          "          \"dependencies\": " ++ renderDependencies stepIndex ++ ",",
          "          \"responsibility\": " ++ jsonString step ++ ",",
          "          \"owned_paths\": " ++ renderStringArray paths ++ ",",
          "          \"patch_goal\": " ++ jsonString step ++ ",",
          "          \"plan\": " ++ jsonString (cadencePlanText spec oneBased) ++ ",",
          "          \"lookahead\": " ++ jsonString (cadenceLookaheadText spec oneBased) ++ ",",
          "          \"notes\": " ++ jsonString ("Linear accelerate plan via Accelerator.DexterPlan; agent=" ++ agent) ++ "",
          "        }"
        ]

renderDependencies :: Int -> String
renderDependencies stepIndex
  | stepIndex <= 1 = "[]"
  | otherwise = "[" ++ jsonString ("stage-" ++ show (stepIndex - 1)) ++ "]"

renderStringArray :: [String] -> String
renderStringArray xs = "[" ++ intercalate ", " (map jsonString xs) ++ "]"

planningInstruction :: [String] -> String -> String
planningInstruction powerups step =
  "Execute one accelerate todo step: " ++ step ++ ". " ++ headerInstruction powerups

headerInstruction :: [String] -> String
headerInstruction powerups
  | "header-patch-first" `elem` powerups = "Prefer a minimal patch sequence with explicit verification after each step."
  | "header-location-scout" `elem` powerups = "Locate exact source spans and dependencies before selecting an implementation step."
  | otherwise = "State the next implementation action and the evidence needed to justify another turn."

jsonString :: String -> String
jsonString value = "\"" ++ concatMap escape value ++ "\""

escape :: Char -> String
escape '"' = "\\\""
escape '\\' = "\\\\"
escape '\n' = "\\n"
escape '\r' = "\\r"
escape '\t' = "\\t"
escape c
  | isControl c = "\\u" ++ pad4 (fromEnum c)
  | otherwise = [c]

pad4 :: Int -> String
pad4 n =
  let digits = "0123456789abcdef"
      go 0 acc = replicate (4 - length acc) '0' ++ acc
      go x acc =
        let (q, r) = x `divMod` 16
         in if q == 0 then go 0 (digits !! r : acc) else go q (digits !! r : acc)
   in go n []
