module Metalgear.Gearbox where

import Data.List
import Metalgear.Model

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

report :: String
report =
  unlines
    [ "metalgear-gearbox: " ++ tag (coherent gears),
      "gear-count: " ++ show (length gears),
      "capability-count: " ++ show (length recoveryPlan),
      "mutation-detected: " ++ tag mutationDetected
    ]
  where
    tag True = "ok"
    tag False = "failed"
