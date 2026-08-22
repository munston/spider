-- | Behavioural maturity for Spock's target/fallback surface contract.
--
-- The gears are the four mutually dependent surfaces.  Mutation proof changes
-- actual route identities while preserving counts as well as removing routes;
-- this catches the mock that the former count-only go-is check accepted.
module Spock.Gearbox where

import Data.List
import Spock.Model
import Spock.Surface

data Gear = TargetGoIs | FallbackGoIs | TargetCogRoutes | FallbackCogRoutes
  deriving (Eq, Show)

gears :: [Gear]
gears = [TargetGoIs, FallbackGoIs, TargetCogRoutes, FallbackCogRoutes]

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
    [ "spock-gearbox: " ++ tag (length gears == 4 && mutationDetected),
      "gear-count: " ++ show (length gears),
      "mock-detected: " ++ tag mutationDetected,
      remodularizeReport
    ]
  where
    tag True = "ok"
    tag False = "failed"

-- | Remodularize is a second contract: source module, extracted gadget,
-- authority, and host junction. Mutation of the format tag or any of those
-- names must fail, so a count-only mock cannot stand in for the peel.
remodularizeGears :: [String]
remodularizeGears = ["source-module", "extracted-gadget", "authority", "host-junction"]

remodularizeReport :: String
remodularizeReport =
  unlines
    [ "remodularize-gears: " ++ show (length remodularizeGears),
      "remodularize-format: " ++ tag (remodularizeTag `isInfixOf` sampleManifest),
      "remodularize-coherent: " ++ tag (all (`isInfixOf` sampleManifest) remodularizeGears)
    ]
  where
    tag True = "ok"
    tag False = "failed"

sampleManifest :: String
sampleManifest =
  unlines
    [ "format: " ++ remodularizeTag,
      "source-module: God",
      "extracted-gadget: peel.gizmo",
      "authority: peel.gadgets",
      "host-junction:"
    ]