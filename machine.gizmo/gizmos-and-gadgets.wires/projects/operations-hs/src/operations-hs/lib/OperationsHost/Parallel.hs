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
-- It reports rather than refuses. Forks is explicitly designed to let any agent
-- overwrite and to reconcile by replay, so blocking a landing here would fight
-- that design. Making the collision loud and immediate is what the plan asks
-- for; deciding what to do about it stays with the agents.
module OperationsHost.Parallel where

import qualified Accelerator
import Control.Exception
import Data.List
import OperationsHost.Base

-- | A path this landing touches that the plan assigns to someone else.
data Trespass = Trespass
  { trespassPath :: String,
    trespassOwners :: [String]
  }

-- | What the plan says about a landing, if there is a plan at all.
data PlanView = PlanView
  { planSlot :: Int,
    planObjective :: String,
    planOwnPaths :: [String],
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

-- | The full plan view for one landing agent.
landingView :: String -> String -> String -> String -> [String] -> IO (Maybe PlanView)
landingView gizmo gadget name agent touched = do
  loaded <- try (Accelerator.loadNamed gizmo gadget name)
  case loaded :: Either SomeException (Either String Accelerator.State) of
    Left _ -> pure Nothing
    Right (Left _) -> pure Nothing
    Right (Right st) ->
      case Accelerator.findSlot (Accelerator.stateCursorSlot st) st of
        Nothing -> pure Nothing
        Just slot ->
          pure
            ( Just
                PlanView
                  { planSlot = Accelerator.slotIndex slot,
                    planObjective = Accelerator.slotObjective slot,
                    planOwnPaths = ownedBy slot agent,
                    planTrespasses = trespassesFor slot agent touched,
                    planCollisions = Accelerator.detectPathCollisions slot
                  }
            )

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

-- | Lines for the landing result, so the same warning reaches llambda.
diagnostics :: PlanView -> [String]
diagnostics view =
  [ "plan: slot " ++ show (planSlot view) ++ " " ++ planObjective view
  ]
    ++ [ "trespass: " ++ trespassPath t ++ " owned by " ++ intercalate ", " (trespassOwners t)
         | t <- planTrespasses view
       ]
    ++ [ "collision: " ++ path ++ " -> " ++ intercalate ", " owners
         | (path, owners) <- planCollisions view
       ]
