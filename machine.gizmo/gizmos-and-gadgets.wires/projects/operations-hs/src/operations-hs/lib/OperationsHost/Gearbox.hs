module OperationsHost.Gearbox where

import Data.List
import qualified OperationsHost.DecisionLedger as Ledger
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

data Gear = Gear
  { gearName :: String,
    gearRelativePath :: FilePath,
    gearTokens :: [String]
  }

data GearboxMaturity = GearboxMaturity
  { maturityGearCount :: Int,
    maturityGearFloor :: Int,
    maturityFailures :: [String],
    maturityTexts :: [(Gear, String)]
  }

gearFloor :: Int
gearFloor = 10

governanceGears :: [Gear]
governanceGears =
  [ Gear "lifecycle" "lib/OperationsHost.hs" ["survivingGuardRefs", "refreshPatchDeletions", "landingViews", "renewOpenScratchpads", "captureReplayQueue", "publishReplayQueue", "Parallel.submissionBlockers"],
    Gear "parallel" "lib/OperationsHost/Parallel.hs" ["landingViews", "workflowCandidates", "trespassesFor", "planQueueBlockers", "submissionBlockers"],
    Gear "queue" "lib/OperationsHost/ReplayQueue.hs" ["LS_SCRATCHPAD_REPLAY_QUEUE_V1", "accepted-underlay", "writeSnapshot"],
    Gear "supervisor" "lib/OperationsHost/QueueSupervisor.hs" ["LS_SCRATCHPAD_SUPERVISOR_JOB_V1", "pendingJobs", "tryWithTargetLock", "recordFailure"],
    Gear "callsign" "lib/OperationsHost/Callsign.hs" ["queueAnnouncement", "own remote branch", "replay-queue coordination"],
    Gear "refs" "lib/OperationsHost/Base.hs" ["targetRef", "gadgetAgentBranch", "mainRef"],
    Gear "contract" "test/Spec.hs" ["queue supervisor promotes ordered scratchpads", "accepted foundation unblocks replay", "queue job survives failed submission", "worktree inspection preserves the staged index"],
    Gear "accelerator-options" "../../../accelerator/src/accelerator/lib/Accelerator.hs" ["requireOptions", "unknown accelerator option", "cog-option-refusal", "queuePredecessorBlockers", "queuePlanIssues"],
    Gear "accelerator-gearbox" "../../../accelerator/src/accelerator/lib/Accelerator/Gearbox.hs" ["accelerator-replay-gearbox", "lane-lifecycle", "mutationDetected"],
    Gear "gearbox" "lib/OperationsHost/Gearbox.hs" ["decisionClosureFailures", "mutationDetected", "GOV-GEARBOX-MATURITY"]
  ]

inspectGovernanceGearbox :: IO GearboxMaturity
inspectGovernanceGearbox = do
  root <- packageRoot
  texts <- mapM (loadGear root) governanceGears
  pure
    GearboxMaturity
      { maturityGearCount = length texts,
        maturityGearFloor = gearFloor,
        maturityFailures = coherenceFailures texts ++ decisionClosureFailures texts,
        maturityTexts = texts
      }

loadGear :: FilePath -> Gear -> IO (Gear, String)
loadGear root gear = do
  text <- RW.readFileStrict (root </> gearRelativePath gear)
  length text `seq` pure (gear, text)

coherenceFailures :: [(Gear, String)] -> [String]
coherenceFailures texts =
  [ gearName gear ++ ": missing token " ++ token
    | (gear, text) <- texts,
      token <- gearTokens gear,
      not (token `isInfixOf` text)
  ]
    ++ mutual "lifecycle" "parallel" "landingViews" texts
    ++ mutual "lifecycle" "refs" "targetRef" texts
    ++ mutual "lifecycle" "refs" "gadgetAgentBranch" texts
    ++ mutual "lifecycle" "queue" "captureReplayQueue" texts
    ++ mutual "lifecycle" "supervisor" "QueueSupervisor" texts
    ++ mutual "lifecycle" "callsign" "publishReplayQueue" texts
    ++ mutual "lifecycle" "parallel" "submissionBlockers" texts
    ++ mutual "parallel" "accelerator-options" "queuePredecessorBlockers" texts

-- LLAMBDA-DESIGN:GOV-GEARBOX-MATURITY
decisionClosureFailures :: [(Gear, String)] -> [String]
decisionClosureFailures texts =
  [ Ledger.decisionId decision ++ ": marker missing from implementation gears"
    | decision <- Ledger.decisions,
      not (any (Ledger.decisionMarker decision `isInfixOf`) (map snd texts))
  ]
    ++ [ Ledger.decisionId decision ++ ": cog missing from lifecycle gear"
         | decision <- Ledger.decisions,
           not (maybe False (Ledger.decisionCog decision `isInfixOf`) (gearText "lifecycle" texts)
                  || maybe False (Ledger.decisionCog decision `isInfixOf`) (gearText "accelerator-options" texts))
       ]
    ++ [ Ledger.decisionId decision ++ ": ledger names absent gear " ++ label
         | decision <- Ledger.decisions,
           label <- Ledger.decisionGears decision,
           gearText label texts == Nothing
       ]

mutual :: String -> String -> String -> [(Gear, String)] -> [String]
mutual left right token texts =
  case (gearText left texts, gearText right texts) of
    (Just a, Just b)
      | token `isInfixOf` a && token `isInfixOf` b -> []
      | otherwise -> [left ++ "-" ++ right ++ ": incoherent token " ++ token]
    _ -> [left ++ "-" ++ right ++ ": missing mutual gear"]

gearText :: String -> [(Gear, String)] -> Maybe String
gearText name texts = lookup name [(gearName gear, text) | (gear, text) <- texts]

mutationDetected :: GearboxMaturity -> Bool
mutationDetected maturity =
  all
    (\damaged -> length damaged < gearFloor || not (null (coherenceFailures damaged)))
    [take i texts ++ drop (i + 1) texts | i <- [0 .. length texts - 1]]
  where
    texts = maturityTexts maturity

packageRoot :: IO FilePath
packageRoot = getCurrentDirectory >>= ascend 16
  where
    marker = "lib" </> "OperationsHost.hs"
    ascend 0 path = fail ("operations-hs package root not found from " ++ path)
    ascend remaining path = do
      found <- doesFileExist (path </> marker)
      if found
        then pure path
        else do
          let parent = takeDirectory path
          if parent == path
            then fail ("operations-hs package root not found from " ++ path)
            else ascend (remaining - 1) parent
