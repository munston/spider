module Spoons where

import qualified Spoons.Gearbox as Gearbox
import Spoons.Recovery
import Spoons.Surface

data VerifiedRoute = VerifiedRoute
  { routeOption :: String,
    routeArgs :: [String],
    routePrecog :: String
  }

data RouteOptout = RouteOptout
  { routeOptoutOption :: String,
    routeOptoutReason :: String
  }

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"snapshot\",\"restore\",\"land\",\"plan\",\"spork-target\",\"spork-fallback\",\"distribute\"]" },
    VerifiedRoute { routeOption = "cog-spoons-gearbox", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"spoons-gearbox: ok\",\"gear-count: 7\",\"mutation-detected: ok\",\"surface-evidence: ok\"]" },
    VerifiedRoute { routeOption = "cog-spoons-surface", routeArgs = [], routePrecog = "\\s -> s == \"cog-spoons-surface: ok\"" },
    VerifiedRoute { routeOption = "cog-spoons-failure", routeArgs = [], routePrecog = "\\s -> s == \"cog-spoons-failure: ok\"" },
    VerifiedRoute { routeOption = "cog-spoons-fallback", routeArgs = [], routePrecog = "\\s -> s == \"cog-spoons-fallback: ok\"" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout { routeOptoutOption = "snapshot", routeOptoutReason = "copies installed recovery executables into the isolated Spoons cache" },
    RouteOptout { routeOptoutOption = "restore", routeOptoutReason = "restores installed executables from the isolated cache" },
    RouteOptout { routeOptoutOption = "land", routeOptoutReason = "runs the linked OperationsHost fallback without invoking operations-hs.exe" },
    RouteOptout { routeOptoutOption = "plan", routeOptoutReason = "runs the linked Accelerator fallback without invoking accelerator.exe" },
    RouteOptout { routeOptoutOption = "spork-target", routeOptoutReason = "explicitly invokes the installed target half of a Spork" },
    RouteOptout { routeOptoutOption = "spork-fallback", routeOptoutReason = "explicitly invokes the linked fallback half of a Spork" },
    RouteOptout { routeOptoutOption = "distribute", routeOptoutReason = "copies the minimal distributable frontend surface" }
  ]

go :: String -> [String] -> IO String
go "--list" [] = pure (show ["snapshot", "restore", "land", "plan", "spork-target", "spork-fallback", "distribute", "cog-spoons-gearbox", "cog-spoons-surface", "cog-spoons-failure", "cog-spoons-fallback"])
go "snapshot" [root] = snapshot root
go "restore" [root] = restore root
go "land" (root : args) = runSporkFallback root "landing" args
go "plan" (root : args) = runSporkFallback root "planning" args
go "spork-target" (name : root : args) = runSporkTarget root name args
go "spork-fallback" (name : root : args) = runSporkFallback root name args
go "distribute" [root, destination] = stageDistribution root destination
go "cog-spoons-gearbox" [] = pure Gearbox.report
go "cog-spoons-surface" [] =
  pure $
    if distributionNames == ["spoons", "metalgear", "llambda-micron"] && map sporkName sporks == ["landing", "planning"] && length (installedCandidates "." (recoveryTools !! 1)) == 4
      then "cog-spoons-surface: ok"
      else "cog-spoons-surface: failed"
go "cog-spoons-failure" [] =
  pure $
    if selectTool True True == Isolated && selectTool False True == Installed && selectTool False False == Missing
      then "cog-spoons-failure: ok"
      else "cog-spoons-failure: failed"
go "cog-spoons-fallback" [] = do
  survives <- fallbackSurvivesMissingTargets
  pure (if survives then "cog-spoons-fallback: ok" else "cog-spoons-fallback: failed")
go option _ = pure ("usage error: " ++ option)
