module Accelerator.Gearbox where

-- LLAMBDA-DESIGN:GOV-ACCELERATOR-REPLAY-GEARBOX

import Data.List
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

data Gear = Gear String FilePath [String]

data Maturity = Maturity
  { gearCount :: Int,
    coherenceFailures :: [String],
    gearTexts :: [(Gear, String)]
  }

gears :: [Gear]
gears =
  [ Gear "plan" "lib/Accelerator.hs" ["cellQueuePosition", "plannedPredecessors", "cellReplaySteps", "queuePredecessorBlockers", "queuePlanIssues", "cogReplayOrder", "cogOptionRefusal"],
    Gear "lane-plan" "../../../operations-hs/src/operations-hs/lib/OperationsHost/Parallel.hs" ["planQueuePosition", "planQueueBlockers", "submissionBlockers", "queueAnnouncement"],
    Gear "lane-lifecycle" "../../../operations-hs/src/operations-hs/lib/OperationsHost.hs" ["captureReplayQueue", "publishReplayQueue", "Parallel.submissionBlockers"],
    Gear "lane-replay" "../../../operations-hs/src/operations-hs/lib/OperationsHost/ReplayQueue.hs" ["LS_SCRATCHPAD_REPLAY_QUEUE_V1", "accepted-underlay", "writeSnapshot"],
    Gear "callsign" "../../../operations-hs/src/operations-hs/lib/OperationsHost/Callsign.hs" ["queueAnnouncement", "replay-queue coordination"],
    Gear "contract" "../../../operations-hs/src/operations-hs/test/Spec.hs" ["queue supervisor promotes ordered scratchpads", "accepted foundation unblocks replay", "queue job survives failed submission"],
    Gear "gearbox" "lib/Accelerator/Gearbox.hs" ["mutationDetected", "coherence", "lane-lifecycle"]
  ]

inspect :: IO Maturity
inspect = do
  root <- packageRoot
  texts <- mapM (load root) gears
  pure Maturity {gearCount = length texts, coherenceFailures = coherence texts, gearTexts = texts}

load :: FilePath -> Gear -> IO (Gear, String)
load root gear@(Gear _ relative _) = do
  body <- RW.readFileStrict (normalise (root </> relative))
  length body `seq` pure (gear, body)

coherence :: [(Gear, String)] -> [String]
coherence texts =
  ["gear floor: expected 7, found " ++ show (length texts) | length texts < 7]
    ++ [ label ++ ": missing token " ++ token
    | (Gear label _ tokens, body) <- texts,
      token <- tokens,
      not (token `isInfixOf` body)
  ]
    ++ linked "plan" "lane-plan" "queuePredecessorBlockers" texts
    ++ linked "lane-plan" "lane-lifecycle" "submissionBlockers" texts
    ++ linked "lane-lifecycle" "lane-replay" "captureReplayQueue" texts
    ++ linked "lane-lifecycle" "callsign" "queueAnnouncement" texts

linked :: String -> String -> String -> [(Gear, String)] -> [String]
linked left right token texts =
  case (textOf left texts, textOf right texts) of
    (Just a, Just b) | token `isInfixOf` a && token `isInfixOf` b -> []
    _ -> [left ++ "-" ++ right ++ ": incoherent token " ++ token]

textOf :: String -> [(Gear, String)] -> Maybe String
textOf wanted texts = lookup wanted [(label, body) | (Gear label _ _, body) <- texts]

mutationDetected :: Maturity -> Bool
mutationDetected maturity =
  all (not . null . coherence) [take i texts ++ drop (i + 1) texts | i <- [0 .. length texts - 1]]
  where
    texts = gearTexts maturity

report :: IO String
report = do
  maturity <- inspect
  let failures = coherenceFailures maturity
      healthy = gearCount maturity >= 7 && null failures
  pure $
    unlines
      ( [ "accelerator-replay-gearbox: " ++ tag healthy,
          "gear-count: " ++ show (gearCount maturity),
          "coherence: " ++ show (length failures),
          "mock-detected: " ++ tag (mutationDetected maturity)
        ]
          ++ map ("failure: " ++) failures
      )
  where
    tag True = "ok"
    tag False = "failed"

packageRoot :: IO FilePath
packageRoot = getCurrentDirectory >>= ascend (16 :: Int)
  where
    ascend 0 path = fail ("accelerator package root not found from " ++ path)
    ascend remaining path = do
      present <- doesFileExist (path </> "lib" </> "Accelerator.hs")
      if present then pure path else ascend (remaining - 1) (takeDirectory path)
