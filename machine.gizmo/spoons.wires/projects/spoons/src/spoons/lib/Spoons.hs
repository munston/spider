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
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"snapshot\",\"restore\",\"land\",\"plan\",\"distribute\"]" },
    VerifiedRoute { routeOption = "cog-spoons-gearbox", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"spoons-gearbox: ok\",\"gear-count: 6\",\"mutation-detected: ok\",\"surface-evidence: ok\"]" },
    VerifiedRoute { routeOption = "cog-spoons-surface", routeArgs = [], routePrecog = "\\s -> s == \"cog-spoons-surface: ok\"" },
    VerifiedRoute { routeOption = "cog-spoons-failure", routeArgs = [], routePrecog = "\\s -> s == \"cog-spoons-failure: ok\"" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout { routeOptoutOption = "snapshot", routeOptoutReason = "copies installed recovery executables into the isolated Spoons cache" },
    RouteOptout { routeOptoutOption = "restore", routeOptoutReason = "restores installed executables from the isolated cache" },
    RouteOptout { routeOptoutOption = "land", routeOptoutReason = "invokes the isolated operations landing interface" },
    RouteOptout { routeOptoutOption = "plan", routeOptoutReason = "invokes the isolated Accelerator planning interface" },
    RouteOptout { routeOptoutOption = "distribute", routeOptoutReason = "copies the minimal distributable frontend surface" }
  ]

go :: String -> [String] -> IO String
go "--list" [] = pure (show ["snapshot", "restore", "land", "plan", "distribute", "cog-spoons-gearbox", "cog-spoons-surface", "cog-spoons-failure"])
go "snapshot" [root] = snapshot root
go "restore" [root] = restore root
go "land" (root : args) = runRecoveryTool root "operations-hs" args
go "plan" (root : args) = runRecoveryTool root "accelerator" args
go "distribute" [root, destination] = stageDistribution root destination
go "cog-spoons-gearbox" [] = pure Gearbox.report
go "cog-spoons-surface" [] =
  pure $
    if distributionNames == ["spoons", "metalgear", "llambda-micron"] && map toolName (take 2 recoveryTools) == ["operations-hs", "accelerator"] && length (installedCandidates "." (recoveryTools !! 1)) == 4
      then "cog-spoons-surface: ok"
      else "cog-spoons-surface: failed"
go "cog-spoons-failure" [] =
  pure $
    if selectTool True True == Isolated && selectTool False True == Installed && selectTool False False == Missing
      then "cog-spoons-failure: ok"
      else "cog-spoons-failure: failed"
go option _ = pure ("usage error: " ++ option)
