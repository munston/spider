module Metalgear.Gearbox where

import Data.List
import Metalgear.Model
import Metalgear.Scan
import Spoons.Recovery

data Gear = Gear String [String]

gears :: [Gear]
gears =
  [ Gear "model" ["Capability", "Evidence", "recoveryPlan"],
    Gear "scan" ["scanPlan", "Finding", "healthy"],
    Gear "cog" ["cog-metalgear-plan", "cog-metalgear-gearbox"],
    Gear "spoons" ["landing", "planning", "installation", "distribution", "compartment-recovery"],
    Gear "spork" ["target", "fallback", "independent-operability"]
  ]

coherent :: [Gear] -> Bool
coherent current = length current >= 5 && all (`isInfixOf` text) required
  where
    text = unlines [name ++ intercalate "," tokens | Gear name tokens <- current]
    required = ["model", "scan", "cog", "spoons", "spork"]

mutationDetected :: Bool
mutationDetected = coherent gears && all (not . coherent) [take i gears ++ drop (i + 1) gears | i <- [0 .. length gears - 1]]

report :: FilePath -> IO String
report root = do
  findings <- scanPlan root
  atomic <- atomicRecoveryCog
  fallback <- fallbackSurvivesMissingTargets
  let operable = healthy findings && atomic && fallback
  pure $
    unlines
      [ "metalgear-gearbox: " ++ tag (coherent gears && mutationDetected && operable),
        "gear-count: " ++ show (length gears),
        "capability-count: " ++ show (length recoveryPlan),
        "mutation-detected: " ++ tag mutationDetected,
        "evidence-operable: " ++ tag (healthy findings),
        "atomic-recovery: " ++ tag atomic,
        "fallback-operable: " ++ tag fallback
      ]
  where
    tag True = "ok"
    tag False = "failed"
