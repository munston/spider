module Spoons.Gearbox where

import Data.List
import Spoons.Surface

data Gear = Gear String [String]

gears :: [Gear]
gears =
  [ Gear "landing" ["OperationsHost.go", "scratchpad-submit", "gadget-land-json-file"],
    Gear "planning" ["Accelerator.go", "scratchpad-queue", "queue-position"],
    Gear "installation" ["snapshot", "restore", "buttons", "gofur"],
    Gear "distribution" ["stageDistribution", "metalgear", "llambda-micron"],
    Gear "compartments" ["gizmo-runtime", "machine.gizmo", "wires"],
    Gear "spork" ["target", "fallback", "runtime-independent"],
    Gear "self" ["cog-spoons-gearbox", "mutation-detected"]
  ]

gearText :: String
gearText = unlines (map render gears) ++ unlines (map toolName recoveryTools) ++ unlines (map sporkFallbackGear sporks)
  where
    render (Gear name tokens) = name ++ ":" ++ intercalate "," tokens

coherent :: [Gear] -> Bool
coherent current = length current >= 7 && all present required
  where
    text = unlines [name ++ ":" ++ intercalate "," tokens | Gear name tokens <- current]
    required = ["landing", "planning", "installation", "distribution", "compartments", "spork", "self"]
    present token = token `isInfixOf` text

mutationDetected :: Bool
mutationDetected = coherent gears && all (not . coherent) mutations
  where
    mutations = [take index gears ++ drop (index + 1) gears | index <- [0 .. length gears - 1]]

report :: String
report =
  unlines
    [ "spoons-gearbox: " ++ tag (coherent gears),
      "gear-count: " ++ show (length gears),
      "mutation-detected: " ++ tag mutationDetected,
      "surface-evidence: " ++ tag (all (`isInfixOf` gearText) ["OperationsHost.go", "Accelerator.go", "gofur", "llambda-micron"])
    ]
  where
    tag True = "ok"
    tag False = "failed"
