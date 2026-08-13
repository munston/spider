module Accelerator where

import Control.Exception
import Control.Monad
import Data.Char
import Data.List
import Data.Time
import Paths_accelerator
import System.Directory
import System.FilePath
import Text.ParserCombinators.ReadP
import Numeric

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

formatTag :: String
formatTag = "LS_FORK_ACCELERATOR_V1"

defaultAgents :: [String]
defaultAgents = ["ed", "edd", "eddy"]

data AgentCell = AgentCell
  { cellResponsibility :: String,
    cellOwnedPaths :: [String],
    cellLookahead :: String,
    cellPlan :: String,
    cellPatchGoal :: String,
    cellAttempts :: [Json],
    cellAccepted :: Json,
    cellNotes :: String,
    cellQueuePosition :: Int,
    cellReplaySteps :: [String]
  }
  deriving (Eq, Show)

data Slot = Slot
  { slotIndex :: Int,
    slotObjective :: String,
    slotStatus :: String,
    slotAgents :: [(String, AgentCell)]
  }
  deriving (Eq, Show)

data State = State
  { stateFormat :: String,
    stateName :: String,
    stateGizmo :: String,
    stateGadget :: String,
    stateCreatedAt :: String,
    stateUpdatedAt :: String,
    stateCursorSlot :: Int,
    stateAgents :: [String],
    stateGlobalObjective :: String,
    stateRules :: [String],
    stateSlots :: [Slot]
  }
  deriving (Eq, Show)

data Json
  = JObject [(String, Json)]
  | JArray [Json]
  | JString String
  | JNumber Int
  | JBool Bool
  | JNull
  deriving (Eq, Show)

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute
      { routeOption = "--list",
        routeArgs = [],
        routePrecog = "\\s -> \"--list\" `isInfixOf` s && \"init\" `isInfixOf` s && \"advance\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "source-check",
        routeArgs = [],
        routePrecog = "\\s -> \"source-check: ok\" `isInfixOf` s && \"haskell-accelerator: present\" `isInfixOf` s && \"runtime: haskell\" `isInfixOf` s && \"lsc1.json: present\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "sample",
        routeArgs = [],
        routePrecog = "\\s -> \"LS_FORK_ACCELERATOR_V1\" `isInfixOf` s && \"lsc1\" `isInfixOf` s && \"agents\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "sample-status",
        routeArgs = [],
        routePrecog = "\\s -> \"lambdascript/core accelerator lsc1\" `isInfixOf` s && \"cursor=1\" `isInfixOf` s && \"ed:\" `isInfixOf` s && \"edd:\" `isInfixOf` s && \"eddy:\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-replay-order",
        routeArgs = [],
        routePrecog = "\\s -> s == \"cog-replay-order: ok\""
      },
    VerifiedRoute
      { routeOption = "cog-option-refusal",
        routeArgs = [],
        routePrecog = "\\s -> s == \"cog-option-refusal: ok\""
      }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout
      { routeOptoutOption = "init",
        routeOptoutReason = "creates accelerator state under forks/accelerators"
      },
    RouteOptout
      { routeOptoutOption = "set-slot",
        routeOptoutReason = "mutates accelerator state"
      },
    RouteOptout
      { routeOptoutOption = "set-agent",
        routeOptoutReason = "mutates accelerator state"
      },
    RouteOptout
      { routeOptoutOption = "attempt",
        routeOptoutReason = "mutates accelerator state"
      },
    RouteOptout
      { routeOptoutOption = "accept",
        routeOptoutReason = "mutates accelerator state"
      },
    RouteOptout
      { routeOptoutOption = "advance",
        routeOptoutReason = "mutates accelerator cursor"
      }
  ]

go :: String -> [String] -> IO String
go "--list" [] =
  pure
    ( show
        [ "--list",
          "source-check",
          "sample",
          "sample-status",
          "cog-replay-order",
          "cog-option-refusal",
          "init",
          "status",
          "set-slot",
          "set-agent",
          "attempt",
          "accept",
          "packet",
          "advance"
        ]
    )
go "--list" _ = pure "--list expects no arguments"
go "source-check" [] = sourceCheck
go "source-check" _ = pure "source-check expects no arguments"
go "sample" [] = readData "forks/accelerators/lambdascript/core/lsc1.json"
go "sample" _ = pure "sample expects no arguments"
go "sample-status" [] = sampleStatus
go "sample-status" _ = pure "sample-status expects no arguments"
go "cog-replay-order" [] = cogReplayOrder
go "cog-option-refusal" [] = cogOptionRefusal
go "init" args = cmdInit args
go "status" args = cmdStatus args
go "set-slot" args = cmdSetSlot args
go "set-agent" args = cmdSetAgent args
go "attempt" args = cmdAttempt args
go "accept" args = cmdAccept args
go "packet" args = cmdPacket args
go "advance" args = cmdAdvance args
go option _ = fail ("unknown accelerator option: " ++ option)

sourceCheck :: IO String
sourceCheck = do
  hs <- doesFileExist "lib/Accelerator.hs"
  sample <- doesDataFileExist "forks/accelerators/lambdascript/core/lsc1.json"
  pure $
    unlines
      [ "source-check: ok",
        "haskell-accelerator: " ++ present hs,
        "runtime: haskell",
        "lsc1.json: " ++ present sample
      ]

sampleStatus :: IO String
sampleStatus = do
  text <- readData "forks/accelerators/lambdascript/core/lsc1.json"
  case parseStateText text of
    Left err -> pure ("sample-status failed: " ++ err)
    Right st -> pure (renderStatus False st)

cogReplayOrder :: IO String
cogReplayOrder = do
  now <- nowText
  let initial = makeState now "machine" "gizmos-and-gadgets" "queue-cog" ["ed", "edd"] 1 "ordered replay"
      accepted = JObject [("status", JString "accepted")]
      afterEd = replaceAgent 1 "ed" (\cell -> cell {cellAccepted = accepted}) initial
      healthy = case (findSlot 1 initial, findSlot 1 afterEd) of
        (Just before, Just after) ->
          map (cellQueuePosition . snd) (queueOrder before) == [1, 2]
            && queuePredecessorBlockers before "edd" == ["ed"]
            && null (queuePredecessorBlockers after "edd")
            && null (queuePlanIssues before)
        _ -> False
  pure (if healthy then "cog-replay-order: ok" else "cog-replay-order: failed")

cogOptionRefusal :: IO String
cogOptionRefusal = do
  result <- try (requireOptions ["--paths"] ["--owned-paths", "src"]) :: IO (Either IOException Options)
  pure (if either (const True) (const False) result then "cog-option-refusal: ok" else "cog-option-refusal: failed")

cmdInit :: [String] -> IO String
cmdInit args =
  case args of
    gizmo : gadget : name : rest -> do
      opts <- requireOptions ["--agents", "--slots", "--objective", "--objective-file", "--force"] rest
      let
          agents = optionMany "--agents" opts defaultAgents
          slotCount = readIntDefault 7 (optionValue "--slots" opts)
          force = optionFlag "--force" opts
      objective <- optionTextIO "--objective" opts
      now <- nowText
      root <- repoRoot
      let cleanGizmo = cleanName "gizmo" gizmo
          cleanGadget = cleanName "gadget" gadget
          cleanAccel = cleanName "accelerator" name
          path = statePath root cleanGizmo cleanGadget cleanAccel
      exists <- doesFileExist path
      if exists && not force
        then pure ("accelerator already exists: " ++ path)
        else do
          let st =
                makeState
                  now
                  cleanGizmo
                  cleanGadget
                  cleanAccel
                  (map (cleanName "agent") agents)
                  slotCount
                  objective
          saveState path st
          pure ("wrote " ++ path)
    _ -> pure "init expects: <gizmo> <gadget> <name> [--agents ...] [--slots n] [--objective text] [--force]"

cmdStatus :: [String] -> IO String
cmdStatus args =
  case args of
    gizmo : gadget : name : rest -> do
      opts <- requireOptions ["--all"] rest
      loaded <- loadNamed gizmo gadget name
      pure $
        case loaded of
          Left err -> err
          Right st -> renderStatus (optionFlag "--all" opts) st
    _ -> pure "status expects: <gizmo> <gadget> <name> [--all]"

cmdSetSlot :: [String] -> IO String
cmdSetSlot args =
  case args of
    gizmo : gadget : name : slotText : rest -> updateNamed gizmo gadget name $ \st -> do
      opts <- requireOptions ["--objective", "--objective-file", "--status"] rest
      let
          ix = readIntDefault (stateCursorSlot st) (Just slotText)
          newStatus = optionValue "--status" opts
      objective <- optionMaybeTextIO "--objective" opts
      pure (replaceSlot ix (updateSlot objective newStatus) st)
    _ -> pure "set-slot expects: <gizmo> <gadget> <name> <slot> [--objective text] [--status text]"

cmdSetAgent :: [String] -> IO String
cmdSetAgent args =
  case args of
    gizmo : gadget : name : agent : slotText : rest -> updateNamed gizmo gadget name $ \st -> do
      opts <- requireOptions ["--responsibility", "--responsibility-file", "--paths", "--lookahead", "--lookahead-file", "--plan", "--plan-file", "--patch-goal", "--patch-goal-file", "--notes", "--notes-file", "--queue-position", "--replay-steps"] rest
      let
          ix = readIntDefault (stateCursorSlot st) (Just slotText)
      responsibility <- optionMaybeTextIO "--responsibility" opts
      lookahead <- optionMaybeTextIO "--lookahead" opts
      plan <- optionMaybeTextIO "--plan" opts
      patchGoal <- optionMaybeTextIO "--patch-goal" opts
      notes <- optionMaybeTextIO "--notes" opts
      queuePosition <- optionPositiveInt "--queue-position" opts
      let paths = optionMaybePaths "--paths" opts
          replaySteps = optionMaybePaths "--replay-steps" opts
          update =
            updateCell
              responsibility
              paths
              lookahead
              plan
              patchGoal
              notes
              queuePosition
              replaySteps
      pure (replaceAgent ix (cleanName "agent" agent) update st)
    _ -> pure "set-agent expects: <gizmo> <gadget> <name> <agent> <slot> [--responsibility text] [--paths a,b] [--lookahead text] [--plan text] [--patch-goal text] [--notes text] [--queue-position n] [--replay-steps a,b]"

cmdAttempt :: [String] -> IO String
cmdAttempt args =
  case args of
    gizmo : gadget : name : agent : slotText : rest -> updateNamed gizmo gadget name $ \st -> do
      now <- nowText
      opts <- requireOptions ["--status", "--patch", "--json-patch-sha256", "--verification", "--error", "--error-file", "--note", "--note-file"] rest
      let
          ix = readIntDefault (stateCursorSlot st) (Just slotText)
          attempt =
            JObject
              [ ("created_at", JString now),
                ("status", JString (optionTextDefault "draft" "--status" opts)),
                ("patch", maybe JNull JString (optionValue "--patch" opts)),
                ("json_patch_sha256", maybe JNull JString (optionValue "--json-patch-sha256" opts)),
                ("verification", maybe JNull JString (optionValue "--verification" opts)),
                ("error", JString ""),
                ("note", JString "")
              ]
      err <- optionTextIO "--error" opts
      note <- optionTextIO "--note" opts
      let attempt' = patchJsonString "error" err (patchJsonString "note" note attempt)
          add cell = cell {cellAttempts = cellAttempts cell ++ [attempt']}
      pure (replaceAgent ix (cleanName "agent" agent) add st)
    _ -> pure "attempt expects: <gizmo> <gadget> <name> <agent> <slot> [--status text] [--patch ref] [--json-patch-sha256 hash] [--verification text] [--error text] [--note text]"

cmdAccept :: [String] -> IO String
cmdAccept args =
  case args of
    gizmo : gadget : name : agent : slotText : rest -> updateNamed gizmo gadget name $ \st -> do
      now <- nowText
      opts <- requireOptions ["--skip", "--patch", "--json-patch-sha256", "--ledger-path", "--sequence", "--note", "--note-file"] rest
      let
          ix = readIntDefault (stateCursorSlot st) (Just slotText)
          status = if optionFlag "--skip" opts then "skipped" else "accepted"
          accepted =
            JObject
              [ ("created_at", JString now),
                ("status", JString status),
                ("patch", maybe JNull JString (optionValue "--patch" opts)),
                ("json_patch_sha256", maybe JNull JString (optionValue "--json-patch-sha256" opts)),
                ("ledger_path", maybe JNull JString (optionValue "--ledger-path" opts)),
                ("sequence", maybe JNull (JNumber . readIntDefault 0 . Just) (optionValue "--sequence" opts)),
                ("note", JString "")
              ]
      note <- optionTextIO "--note" opts
      let set cell = cell {cellAccepted = patchJsonString "note" note accepted}
      pure (replaceAgent ix (cleanName "agent" agent) set st)
    _ -> pure "accept expects: <gizmo> <gadget> <name> <agent> <slot> [--skip] [--patch ref] [--json-patch-sha256 hash] [--ledger-path path] [--sequence n] [--note text]"

cmdPacket :: [String] -> IO String
cmdPacket args =
  case args of
    gizmo : gadget : name : agent : rest -> do
      opts <- requireOptions ["--slot"] rest
      loaded <- loadNamed gizmo gadget name
      pure $
        case loaded of
          Left err -> err
          Right st ->
            let ix = readIntDefault (stateCursorSlot st) (optionValue "--slot" opts)
             in renderPacket ix (cleanName "agent" agent) st
    _ -> pure "packet expects: <gizmo> <gadget> <name> <agent> [--slot n]"

cmdAdvance :: [String] -> IO String
cmdAdvance args =
  case args of
    gizmo : gadget : name : rest -> updateNamed gizmo gadget name $ \st -> do
      opts <- requireOptions ["--force"] rest
      let
          force = optionFlag "--force" opts
          current = stateCursorSlot st
      case findSlot current st of
        Nothing -> pure st
        Just slot
          | not force && not (slotReady slot) -> pure st
          | current >= length (stateSlots st) -> pure st
          | otherwise ->
              pure $
                replaceSlot current (\s -> s {slotStatus = "complete"}) $
                  st {stateCursorSlot = current + 1}
    _ -> pure "advance expects: <gizmo> <gadget> <name> [--force]"

updateNamed :: String -> String -> String -> (State -> IO State) -> IO String
updateNamed gizmo gadget name f = do
  root <- repoRoot
  let path = statePath root (cleanName "gizmo" gizmo) (cleanName "gadget" gadget) (cleanName "accelerator" name)
  exists <- doesFileExist path
  if not exists
    then pure ("missing accelerator state: " ++ path)
    else do
      loaded <- parseStateText <$> readFile path
      case loaded of
        Left err -> pure err
        Right st -> do
          next <- f st
          now <- nowText
          saveState path (next {stateUpdatedAt = now})
          pure ("wrote " ++ path)

loadNamed :: String -> String -> String -> IO (Either String State)
loadNamed gizmo gadget name = do
  root <- repoRoot
  let path = statePath root (cleanName "gizmo" gizmo) (cleanName "gadget" gadget) (cleanName "accelerator" name)
  exists <- doesFileExist path
  if not exists
    then pure (Left ("missing accelerator state: " ++ path))
    else parseStateText <$> readFile path

makeState :: String -> String -> String -> String -> [String] -> Int -> String -> State
makeState now gizmo gadget name agents slots objective =
  State
    { stateFormat = formatTag,
      stateName = name,
      stateGizmo = gizmo,
      stateGadget = gadget,
      stateCreatedAt = now,
      stateUpdatedAt = now,
      stateCursorSlot = 1,
      stateAgents = agents,
      stateGlobalObjective = objective,
      stateRules =
        [ "Each agent keeps a distinct responsibility track.",
          "For every turn, each agent maintains current implementation, next-slot complete plan, and plus-two lookahead.",
          "Compile or verification failures enter an attempt loop for the same slot.",
          "A slot advances only after every active agent has an accepted patch or is explicitly marked skipped.",
          "JSON landing records replay history; lane propagation belongs to audited amalgamation."
        ],
      stateSlots = [emptySlot i agents | i <- [1 .. max 1 slots]]
    }

emptySlot :: Int -> [String] -> Slot
emptySlot ix agents =
  Slot
    { slotIndex = ix,
      slotObjective = "",
      slotStatus = "open",
      slotAgents = [(agent, emptyCell position) | (position, agent) <- zip [1 ..] agents]
    }

emptyCell :: Int -> AgentCell
emptyCell position =
  AgentCell
    { cellResponsibility = "",
      cellOwnedPaths = [],
      cellLookahead = "",
      cellPlan = "",
      cellPatchGoal = "",
      cellAttempts = [],
      cellAccepted = JNull,
      cellNotes = "",
      cellQueuePosition = position,
      cellReplaySteps = []
    }

renderStatus :: Bool -> State -> String
renderStatus allSlots st =
  unlines $
    [ stateGizmo st ++ "/" ++ stateGadget st ++ " accelerator " ++ stateName st ++ " current=" ++ show (stateCursorSlot st),
      "format: " ++ stateFormat st,
      "objective: " ++ stateGlobalObjective st
    ]
      ++ concatMap renderSlotStatus selected
  where
    selected =
      if allSlots
        then stateSlots st
        else maybe [] (: []) (findSlot (stateCursorSlot st) st)

renderSlotStatus :: Slot -> [String]
renderSlotStatus slot =
  ("slot " ++ show (slotIndex slot) ++ ": " ++ slotStatus slot ++ " " ++ slotObjective slot)
    : map renderAgentStatus (slotAgents slot)
      ++ map renderCollision (detectPathCollisions slot)

renderAgentStatus :: (String, AgentCell) -> String
renderAgentStatus (agent, cell) =
  "  "
    ++ agent
    ++ ": "
    ++ acceptedStatus cell
    ++ "; attempts="
    ++ show (length (cellAttempts cell))
    ++ "; latest="
    ++ latestAttemptStatus cell
    ++ "; responsibility="
    ++ cellResponsibility cell

renderCollision :: (String, [String]) -> String
renderCollision (path, agents) = "  collision: " ++ path ++ " -> " ++ intercalate ", " agents

renderPacket :: Int -> String -> State -> String
renderPacket ix agent st =
  case findSlot ix st of
    Nothing -> "unknown slot: " ++ show ix
    Just slot ->
      case lookup agent (slotAgents slot) of
        Nothing -> "agent " ++ agent ++ " is not active in slot " ++ show ix
        Just cell ->
          unlines
            [ stateGizmo st ++ "/" ++ stateGadget st ++ " " ++ stateName st ++ " slot " ++ show ix ++ " agent " ++ agent,
              "objective: " ++ slotObjective slot,
              "responsibility: " ++ cellResponsibility cell,
              "owned paths: " ++ intercalate ", " (cellOwnedPaths cell),
              "patch goal: " ++ cellPatchGoal cell,
              "plan: " ++ cellPlan cell,
              "lookahead: " ++ cellLookahead cell,
              "notes: " ++ cellNotes cell
            ]

slotReady :: Slot -> Bool
slotReady slot = all (acceptedOrSkipped . snd) (slotAgents slot)

acceptedOrSkipped :: AgentCell -> Bool
acceptedOrSkipped cell =
  case cellAccepted cell of
    JObject fields ->
      case lookup "status" fields of
        Just (JString status) -> status `elem` ["accepted", "skipped"]
        _ -> True
    _ -> False

acceptedStatus :: AgentCell -> String
acceptedStatus cell =
  case cellAccepted cell of
    JObject fields ->
      case lookup "status" fields of
        Just (JString status) -> status
        _ -> "accepted"
    _ -> "open"

latestAttemptStatus :: AgentCell -> String
latestAttemptStatus cell =
  case reverse (cellAttempts cell) of
    JObject fields : _ ->
      case lookup "status" fields of
        Just (JString status) -> status
        _ -> "unknown"
    _ -> "none"

detectPathCollisions :: Slot -> [(String, [String])]
detectPathCollisions slot =
  [ (path, agents)
    | path <- sort (nub (concatMap (cellOwnedPaths . snd) (slotAgents slot))),
      let agents = [agent | (agent, cell) <- slotAgents slot, path `elem` cellOwnedPaths cell],
      length agents > 1
  ]

queueOrder :: Slot -> [(String, AgentCell)]
queueOrder slot = sortOn (\(name, cell) -> (cellQueuePosition cell, name)) (slotAgents slot)

plannedPredecessors :: Slot -> String -> [String]
plannedPredecessors slot agent =
  map fst (takeWhile ((/= agent) . fst) (queueOrder slot))

queuePredecessorBlockers :: Slot -> String -> [String]
queuePredecessorBlockers slot agent =
  [ name
    | name <- plannedPredecessors slot agent,
      Just cell <- [lookup name (slotAgents slot)],
      cellAccepted cell == JNull
  ]

queuePlanIssues :: Slot -> [String]
queuePlanIssues slot =
  [ "queue position must be positive for " ++ name
    | (name, cell) <- slotAgents slot,
      cellQueuePosition cell <= 0
  ]
    ++ [ "duplicate queue position " ++ show position ++ ": " ++ intercalate ", " names
       | (position, names) <- duplicatePositions,
         length names > 1
       ]
    ++ [ "path owned by more than one agent: " ++ path ++ " (" ++ intercalate ", " agents ++ ")"
       | (path, agents) <- detectPathCollisions slot
       ]
  where
    duplicatePositions =
      [ (position, [name | (name, cell) <- slotAgents slot, cellQueuePosition cell == position])
        | position <- sort (nub (map (cellQueuePosition . snd) (slotAgents slot)))
      ]

findSlot :: Int -> State -> Maybe Slot
findSlot ix st =
  case [slot | slot <- stateSlots st, slotIndex slot == ix] of
    slot : _ -> Just slot
    [] -> Nothing

replaceSlot :: Int -> (Slot -> Slot) -> State -> State
replaceSlot ix f st =
  st {stateSlots = map replace (stateSlots st)}
  where
    replace slot
      | slotIndex slot == ix = f slot
      | otherwise = slot

updateSlot :: Maybe String -> Maybe String -> Slot -> Slot
updateSlot objective status slot =
  slot
    { slotObjective = maybe (slotObjective slot) id objective,
      slotStatus = maybe (slotStatus slot) id status
    }

replaceAgent :: Int -> String -> (AgentCell -> AgentCell) -> State -> State
replaceAgent ix agent f =
  addTopAgent . replaceSlot ix (\slot -> slot {slotAgents = ensureAgent agent (map replace (slotAgents slot))})
  where
    addTopAgent st
      | agent `elem` stateAgents st = st
      | otherwise = st {stateAgents = stateAgents st ++ [agent]}
    replace (name, cell)
      | name == agent = (name, f cell)
      | otherwise = (name, cell)
    ensureAgent name agents
      | any ((== name) . fst) agents = agents
      | otherwise =
          let nextPosition = 1 + maximum (0 : map (cellQueuePosition . snd) agents)
           in agents ++ [(name, f (emptyCell nextPosition))]

updateCell :: Maybe String -> Maybe [String] -> Maybe String -> Maybe String -> Maybe String -> Maybe String -> Maybe Int -> Maybe [String] -> AgentCell -> AgentCell
updateCell responsibility paths lookahead plan patchGoal notes queuePosition replaySteps cell =
  cell
    { cellResponsibility = maybe (cellResponsibility cell) id responsibility,
      cellOwnedPaths = maybe (cellOwnedPaths cell) id paths,
      cellLookahead = maybe (cellLookahead cell) id lookahead,
      cellPlan = maybe (cellPlan cell) id plan,
      cellPatchGoal = maybe (cellPatchGoal cell) id patchGoal,
      cellNotes = maybe (cellNotes cell) id notes,
      cellQueuePosition = maybe (cellQueuePosition cell) id queuePosition,
      cellReplaySteps = maybe (cellReplaySteps cell) id replaySteps
    }

parseStateText :: String -> Either String State
parseStateText text = do
  value <- parseJson text
  stateFromJson value

stateFromJson :: Json -> Either String State
stateFromJson value = do
  object <- asObject "accelerator" value
  fmt <- lookupString "format" object
  if fmt /= formatTag
    then Left ("invalid accelerator format: " ++ fmt)
    else do
      cursor <- lookupObject "cursor" object
      slot <- lookupNumber "slot" cursor
      slots <- lookupArray "slots" object >>= mapM slotFromJson
      pure
        State
          { stateFormat = fmt,
            stateName = lookupStringDefault "" "name" object,
            stateGizmo = lookupStringDefault "" "gizmo" object,
            stateGadget = lookupStringDefault "" "gadget" object,
            stateCreatedAt = lookupStringDefault "" "created_at" object,
            stateUpdatedAt = lookupStringDefault "" "updated_at" object,
            stateCursorSlot = slot,
            stateAgents = lookupStringArrayDefault [] "agents" object,
            stateGlobalObjective = lookupStringDefault "" "global_objective" object,
            stateRules = lookupStringArrayDefault [] "rules" object,
            stateSlots = slots
          }

slotFromJson :: Json -> Either String Slot
slotFromJson value = do
  object <- asObject "slot" value
  agentsObject <- lookupObject "agents" object
  agents <- mapM agentFromJson agentsObject
  pure
    Slot
      { slotIndex = lookupNumberDefault 0 "index" object,
        slotObjective = lookupStringDefault "" "objective" object,
        slotStatus = lookupStringDefault "" "status" object,
        slotAgents = agents
      }

agentFromJson :: (String, Json) -> Either String (String, AgentCell)
agentFromJson (name, value) = do
  object <- asObject ("agent " ++ name) value
  pure
    ( name,
      AgentCell
        { cellResponsibility = lookupStringDefault "" "responsibility" object,
          cellOwnedPaths = lookupStringArrayDefault [] "owned_paths" object,
          cellLookahead = lookupStringDefault "" "lookahead" object,
          cellPlan = lookupStringDefault "" "plan" object,
          cellPatchGoal = lookupStringDefault "" "patch_goal" object,
          cellAttempts = lookupJsonArrayDefault [] "attempts" object,
          cellAccepted = lookupJsonDefault JNull "accepted" object,
          cellNotes = lookupStringDefault "" "notes" object,
          cellQueuePosition = lookupNumberDefault 0 "queue_position" object,
          cellReplaySteps = lookupStringArrayDefault [] "replay_steps" object
        }
    )

stateToJson :: State -> Json
stateToJson st =
  JObject
    [ ("format", JString (stateFormat st)),
      ("name", JString (stateName st)),
      ("gizmo", JString (stateGizmo st)),
      ("gadget", JString (stateGadget st)),
      ("created_at", JString (stateCreatedAt st)),
      ("updated_at", JString (stateUpdatedAt st)),
      ("cursor", JObject [("slot", JNumber (stateCursorSlot st))]),
      ("agents", JArray (map JString (stateAgents st))),
      ("global_objective", JString (stateGlobalObjective st)),
      ("rules", JArray (map JString (stateRules st))),
      ("slots", JArray (map slotToJson (stateSlots st)))
    ]

slotToJson :: Slot -> Json
slotToJson slot =
  JObject
    [ ("agents", JObject [(name, cellToJson cell) | (name, cell) <- slotAgents slot]),
      ("index", JNumber (slotIndex slot)),
      ("objective", JString (slotObjective slot)),
      ("status", JString (slotStatus slot))
    ]

cellToJson :: AgentCell -> Json
cellToJson cell =
  JObject
    [ ("accepted", cellAccepted cell),
      ("attempts", JArray (cellAttempts cell)),
      ("lookahead", JString (cellLookahead cell)),
      ("notes", JString (cellNotes cell)),
      ("owned_paths", JArray (map JString (cellOwnedPaths cell))),
      ("patch_goal", JString (cellPatchGoal cell)),
      ("plan", JString (cellPlan cell)),
      ("queue_position", JNumber (cellQueuePosition cell)),
      ("replay_steps", JArray (map JString (cellReplaySteps cell))),
      ("responsibility", JString (cellResponsibility cell))
    ]

saveState :: FilePath -> State -> IO ()
saveState path st = do
  createDirectoryIfMissing True (takeDirectory path)
  writeFile path (renderJson (stateToJson st) ++ "\n")

renderJson :: Json -> String
renderJson = renderJsonIndent 0

renderJsonIndent :: Int -> Json -> String
renderJsonIndent indent value =
  case value of
    JObject fields ->
      "{\n"
        ++ intercalate ",\n" [spaces (indent + 2) ++ renderString key ++ ": " ++ renderJsonIndent (indent + 2) item | (key, item) <- fields]
        ++ "\n"
        ++ spaces indent
        ++ "}"
    JArray items ->
      case items of
        [] -> "[]"
        _ ->
          "[\n"
            ++ intercalate ",\n" [spaces (indent + 2) ++ renderJsonIndent (indent + 2) item | item <- items]
            ++ "\n"
            ++ spaces indent
            ++ "]"
    JString text -> renderString text
    JNumber n -> show n
    JBool True -> "true"
    JBool False -> "false"
    JNull -> "null"

renderString :: String -> String
renderString text = "\"" ++ concatMap escape text ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape '\t' = "\\t"
    escape c = [c]

parseJson :: String -> Either String Json
parseJson text =
  case readP_to_S (skipSpaces *> jsonValue <* skipSpaces <* eof) text of
    [] -> Left "invalid json"
    matches -> Right (fst (last matches))

jsonValue :: ReadP Json
jsonValue =
  jsonObject
    <++ jsonArray
    <++ (JString <$> jsonString)
    <++ jsonBool
    <++ jsonNull
    <++ jsonNumber

jsonObject :: ReadP Json
jsonObject = do
  _ <- char '{'
  skipSpaces
  pairs <- jsonPair `sepBy` comma
  skipSpaces
  _ <- char '}'
  pure (JObject pairs)

jsonPair :: ReadP (String, Json)
jsonPair = do
  key <- jsonString
  skipSpaces
  _ <- char ':'
  skipSpaces
  value <- jsonValue
  skipSpaces
  pure (key, value)

jsonArray :: ReadP Json
jsonArray = do
  _ <- char '['
  skipSpaces
  values <- jsonValue `sepBy` comma
  skipSpaces
  _ <- char ']'
  pure (JArray values)

comma :: ReadP Char
comma = skipSpaces *> char ',' <* skipSpaces

jsonString :: ReadP String
jsonString = do
  _ <- char '"'
  chars <- jsonStringChars
  _ <- char '"'
  pure chars

jsonStringChars :: ReadP String
jsonStringChars =
  option [] $ do
    c <- jsonStringChar
    cs <- jsonStringChars
    pure (c : cs)

jsonStringChar :: ReadP Char
jsonStringChar = escapedChar <++ satisfy (\c -> c /= '"' && c /= '\\')

escapedChar :: ReadP Char
escapedChar = do
  _ <- char '\\'
  (char '"' *> pure '"')
    <++ (char '\\' *> pure '\\')
    <++ (char '/' *> pure '/')
    <++ (char 'b' *> pure '\b')
    <++ (char 'f' *> pure '\f')
    <++ (char 'n' *> pure '\n')
    <++ (char 'r' *> pure '\r')
    <++ (char 't' *> pure '\t')
    <++ unicodeChar

unicodeChar :: ReadP Char
unicodeChar = do
  _ <- char 'u'
  digits <- countHex 4
  case readHex digits of
    (n, "") : _ -> pure (chr n)
    _ -> pfail

countHex :: Int -> ReadP String
countHex n =
  if n <= 0
    then pure []
    else do
      c <- satisfy isHexDigit
      cs <- countHex (n - 1)
      pure (c : cs)

jsonBool :: ReadP Json
jsonBool =
  (string "true" *> pure (JBool True))
    <++ (string "false" *> pure (JBool False))

jsonNull :: ReadP Json
jsonNull = string "null" *> pure JNull

jsonNumber :: ReadP Json
jsonNumber = do
  sign <- option "" (string "-")
  digits <- munch1 isDigit
  pure (JNumber (read (sign ++ digits)))

asObject :: String -> Json -> Either String [(String, Json)]
asObject _ (JObject fields) = Right fields
asObject label _ = Left (label ++ " is not an object")

lookupObject :: String -> [(String, Json)] -> Either String [(String, Json)]
lookupObject key object =
  case lookup key object of
    Just (JObject fields) -> Right fields
    Just _ -> Left (key ++ " is not an object")
    Nothing -> Left ("missing key: " ++ key)

lookupArray :: String -> [(String, Json)] -> Either String [Json]
lookupArray key object =
  case lookup key object of
    Just (JArray values) -> Right values
    Just _ -> Left (key ++ " is not an array")
    Nothing -> Left ("missing key: " ++ key)

lookupString :: String -> [(String, Json)] -> Either String String
lookupString key object =
  case lookup key object of
    Just (JString value) -> Right value
    Just _ -> Left (key ++ " is not a string")
    Nothing -> Left ("missing key: " ++ key)

lookupStringDefault :: String -> String -> [(String, Json)] -> String
lookupStringDefault fallback key object =
  case lookup key object of
    Just (JString value) -> value
    _ -> fallback

lookupNumber :: String -> [(String, Json)] -> Either String Int
lookupNumber key object =
  case lookup key object of
    Just (JNumber value) -> Right value
    Just _ -> Left (key ++ " is not a number")
    Nothing -> Left ("missing key: " ++ key)

lookupNumberDefault :: Int -> String -> [(String, Json)] -> Int
lookupNumberDefault fallback key object =
  case lookup key object of
    Just (JNumber value) -> value
    _ -> fallback

lookupStringArrayDefault :: [String] -> String -> [(String, Json)] -> [String]
lookupStringArrayDefault fallback key object =
  case lookup key object of
    Just (JArray values) -> [value | JString value <- values]
    _ -> fallback

lookupJsonArrayDefault :: [Json] -> String -> [(String, Json)] -> [Json]
lookupJsonArrayDefault fallback key object =
  case lookup key object of
    Just (JArray values) -> values
    _ -> fallback

lookupJsonDefault :: Json -> String -> [(String, Json)] -> Json
lookupJsonDefault fallback key object =
  case lookup key object of
    Just value -> value
    Nothing -> fallback

patchJsonString :: String -> String -> Json -> Json
patchJsonString key value (JObject fields) =
  JObject (map replace fields)
  where
    replace (name, old)
      | name == key = (name, JString value)
      | otherwise = (name, old)
patchJsonString _ _ value = value

data Options = Options [String] [(String, [String])]

parseOptions :: [String] -> Options
parseOptions = goOptions [] []
  where
    goOptions pos opts [] = Options (reverse pos) (reverse opts)
    goOptions pos opts (flag : rest)
      | "--" `isPrefix` flag =
          let (values, more) = span (not . isPrefix "--") rest
           in goOptions pos ((flag, values) : opts) more
      | otherwise = goOptions (flag : pos) opts rest

-- | Reject misspelled and repeated options at the command boundary.  An
-- ignored ownership or queue option changes the meaning of a parallel plan, so
-- treating it as a harmless extra argument is unsafe.
requireOptions :: [String] -> [String] -> IO Options
requireOptions allowed raw = do
  let parsed@(Options positionals options) = parseOptions raw
      names = map fst options
      unknown = nub [name | name <- names, name `notElem` allowed]
      repeated = nub [name | name <- names, length (filter (== name) names) > 1]
      flagWithValues = [name | (name, values) <- options, name `elem` flagOptions, not (null values)]
  unless (null positionals) (fail ("unexpected accelerator argument(s): " ++ unwords positionals))
  unless (null unknown) (fail ("unknown accelerator option(s): " ++ unwords unknown))
  unless (null repeated) (fail ("repeated accelerator option(s): " ++ unwords repeated))
  unless (null flagWithValues) (fail ("accelerator flag does not take a value: " ++ unwords flagWithValues))
  pure parsed
  where
    flagOptions = ["--force", "--all", "--skip"]

optionFlag :: String -> Options -> Bool
optionFlag key (Options _ opts) = maybe False null (lookup key opts)

optionValue :: String -> Options -> Maybe String
optionValue key (Options _ opts) =
  case lookup key opts of
    Just (value : _) -> Just value
    _ -> Nothing

optionText :: String -> Options -> String
optionText key opts = maybe "" id (optionValue key opts)

optionMaybeText :: String -> Options -> Maybe String
optionMaybeText = optionValue

optionTextIO :: String -> Options -> IO String
optionTextIO key opts =
  case optionValue key opts of
    Just value -> pure value
    Nothing ->
      case optionValue (key ++ "-file") opts of
        Just path -> trim <$> readFile path
        Nothing -> pure ""

optionMaybeTextIO :: String -> Options -> IO (Maybe String)
optionMaybeTextIO key opts =
  case optionValue key opts of
    Just value -> pure (Just value)
    Nothing ->
      case optionValue (key ++ "-file") opts of
        Just path -> Just . trim <$> readFile path
        Nothing -> pure Nothing

optionTextDefault :: String -> String -> Options -> String
optionTextDefault fallback key opts = maybe fallback id (optionValue key opts)

optionMany :: String -> Options -> [String] -> [String]
optionMany key (Options _ opts) fallback =
  case lookup key opts of
    Just values | not (null values) -> values
    _ -> fallback

optionMaybePaths :: String -> Options -> Maybe [String]
optionMaybePaths key opts = parsePaths <$> optionValue key opts

optionPositiveInt :: String -> Options -> IO (Maybe Int)
optionPositiveInt key opts =
  case optionValue key opts of
    Nothing -> pure Nothing
    Just raw ->
      case reads raw of
        [(number, "")] | number > (0 :: Int) -> pure (Just number)
        _ -> fail (key ++ " requires a positive integer")

parsePaths :: String -> [String]
parsePaths raw =
  sort (nub [normalisePath path | path <- splitComma raw, not (null (trim path))])

splitComma :: String -> [String]
splitComma text =
  case break (== ',') text of
    (chunk, ',' : rest) -> chunk : splitComma rest
    (chunk, _) -> [chunk]

readIntDefault :: Int -> Maybe String -> Int
readIntDefault fallback text =
  case text of
    Just raw ->
      case reads raw of
        [(n, "")] -> n
        _ -> fallback
    Nothing -> fallback

repoRoot :: IO FilePath
repoRoot = do
  cwd <- getCurrentDirectory
  findUp cwd
  where
    findUp dir = do
      git <- doesDirectoryExist (dir </> ".git")
      if git
        then pure dir
        else do
          let parent = takeDirectory dir
          if parent == dir then pure cwdFallback else findUp parent
    cwdFallback = "."

statePath :: FilePath -> String -> String -> String -> FilePath
statePath root gizmo gadget name =
  root </> "forks" </> "accelerators" </> gizmo </> gadget </> name ++ ".json"

readData :: FilePath -> IO String
readData rel = getDataFileName rel >>= readFile

doesDataFileExist :: FilePath -> IO Bool
doesDataFileExist rel = getDataFileName rel >>= doesFileExist

nowText :: IO String
nowText = show <$> getCurrentTime

cleanName :: String -> String -> String
cleanName kind value =
  let name = trim value
   in if validName name then name else error ("invalid " ++ kind ++ " name: " ++ value)

validName :: String -> Bool
validName [] = False
validName (x : xs) = isAlphaNum x && all validChar xs

validChar :: Char -> Bool
validChar c = isAlphaNum c || c `elem` "._-"

normalisePath :: String -> String
normalisePath = map slash . trim
  where
    slash '\\' = '/'
    slash c = c

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

present :: Bool -> String
present True = "present"
present False = "missing"

spaces :: Int -> String
spaces n = replicate n ' '

isPrefix :: String -> String -> Bool
isPrefix prefix text = take (length prefix) text == prefix
