module LlambdaConnector.Gearbox where

import Data.List

data Gear = Gear
  { gearName :: String,
    gearOk :: Bool
  }

expectedGears :: [String]
expectedGears =
  [ "CONN-COLLECTION-SYMBOL",
    "CONN-IDENTITY-ED25519",
    "CONN-ORIGIN-GATE",
    "CONN-ENVELOPE-SCHEMA",
    "CONN-PATCH-PATH",
    "CONN-TOKEN-AUTH",
    "CONN-WATCH-BASELINE",
    "CONN-WATCH-READY",
    "CONN-WATCH-COMPLETION",
    "CONN-WATCH-STABLE",
    "CONN-REPL-HANDLE",
    "CONN-VERSION-STAMP",
    "CONN-PATCH-IDEMPOTENT",
    "CONN-MICRON-TRUSTED-ROOT",
    "CONN-SPAWN-RESULT",
    "CONN-MICRON-CLASSIFY",
    "CONN-DIAGNOSTICS-LIMIT",
    "CONN-SIGNED-PUBLISH",
    "CONN-SIGNED-ACK",
    "CONN-RESULT-SEQUENCE",
    "CONN-MESSAGE-CANONICAL",
    "CONN-MESSAGE-SEQUENCE"
  ]

mutualGears :: [(String, String)]
mutualGears =
  [ ("CONN-ENVELOPE-SCHEMA", "CONN-PATCH-PATH"),
    ("CONN-TOKEN-AUTH", "CONN-ORIGIN-GATE"),
    ("CONN-WATCH-BASELINE", "CONN-WATCH-STABLE"),
    ("CONN-WATCH-READY", "CONN-WATCH-COMPLETION"),
    ("CONN-REPL-HANDLE", "CONN-WATCH-COMPLETION"),
    ("CONN-MICRON-TRUSTED-ROOT", "CONN-MICRON-CLASSIFY"),
    ("CONN-PATCH-IDEMPOTENT", "CONN-RESULT-SEQUENCE"),
    ("CONN-SIGNED-PUBLISH", "CONN-SIGNED-ACK"),
    ("CONN-IDENTITY-ED25519", "CONN-MESSAGE-CANONICAL"),
    ("CONN-MESSAGE-CANONICAL", "CONN-MESSAGE-SEQUENCE")
  ]

gearboxHealthy :: [Gear] -> Bool
gearboxHealthy gears =
  sort (map gearName gears) == sort expectedGears
    && all gearOk gears
    && all (coherent gears) mutualGears

coherent :: [Gear] -> (String, String) -> Bool
coherent gears (left, right) = lookupGear left gears == lookupGear right gears

lookupGear :: String -> [Gear] -> Maybe Bool
lookupGear name gears = gearOk <$> find ((== name) . gearName) gears

mutationDetected :: [Gear] -> Bool
mutationDetected gears =
  gearboxHealthy gears
    && all (not . gearboxHealthy) (dropMutations gears ++ flipMutations gears)

dropMutations :: [Gear] -> [[Gear]]
dropMutations gears = [take index gears ++ drop (index + 1) gears | index <- [0 .. length gears - 1]]

flipMutations :: [Gear] -> [[Gear]]
flipMutations gears =
  [ take index gears ++ [gear {gearOk = not (gearOk gear)}] ++ drop (index + 1) gears
    | (index, gear) <- zip [0 ..] gears
  ]
