-- | Behavioural maturity for Spock's target/fallback surface contract.
--
-- The gears are the four mutually dependent surfaces.  Mutation proof changes
-- actual route identities while preserving counts as well as removing routes;
-- this catches the mock that the former count-only go-is check accepted.
module Spock.Gearbox where

import Spock.Model
import Spock.Surface

data Gear = TargetGoIs | FallbackGoIs | TargetCogRoutes | FallbackCogRoutes | PatchRecovery
  deriving (Eq, Show)

gears :: [Gear]
gears = [TargetGoIs, FallbackGoIs, TargetCogRoutes, FallbackCogRoutes, PatchRecovery]

coherent :: RouteSurface -> RouteSurface -> Bool
coherent = sameSurface

mutationDetected :: Bool
mutationDetected =
  coherent target target
    && all (not . uncurry coherent) mutations
  where
    target = RouteSurface ["Sample.go"] ["alpha", "beta"]
    mutations =
      [ (target, RouteSurface ["Different.go"] ["alpha", "beta"]),
        (target, RouteSurface [] ["alpha", "beta"]),
        (target, RouteSurface ["Sample.go"] ["alpha", "different"]),
        (target, RouteSurface ["Sample.go"] ["alpha"])
      ]

report :: String
report =
  unlines
    [ "spock-gearbox: " ++ tag (length gears == 5 && mutationDetected),
      "gear-count: " ++ show (length gears),
      "mock-detected: " ++ tag mutationDetected
    ]
  where
    tag True = "ok"
    tag False = "failed"
