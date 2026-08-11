module Metalgear where

import qualified Metalgear.Gearbox as Gearbox
import Metalgear.Model
import Metalgear.Scan
import System.Directory
import System.FilePath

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
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"plan\",\"check\",\"cog-metalgear-plan\",\"cog-metalgear-gearbox\"]" },
    VerifiedRoute { routeOption = "cog-metalgear-plan", routeArgs = [], routePrecog = "\\s -> \"cog-metalgear-plan: ok\" `isInfixOf` s && \"capabilities: 5\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "cog-metalgear-gearbox", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"metalgear-gearbox: ok\",\"gear-count: 4\",\"capability-count: 5\",\"mutation-detected: ok\"]" },
    VerifiedRoute { routeOption = "cog-metalgear-operability", routeArgs = [], routePrecog = "\\s -> s == \"cog-metalgear-operability: ok\"" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout { routeOptoutOption = "check", routeOptoutReason = "reads implementation evidence across gadget boundaries" }
  ]

go :: String -> [String] -> IO String
go "--list" [] = pure (show ["plan", "check", "cog-metalgear-plan", "cog-metalgear-gearbox", "cog-metalgear-operability"])
go "plan" [] = pure renderPlan
go "check" [root] = renderFindings <$> scanPlan root
go "cog-metalgear-plan" [] = pure ("cog-metalgear-plan: " ++ tag (length recoveryPlan == 5) ++ "\ncapabilities: " ++ show (length recoveryPlan))
go "cog-metalgear-gearbox" [] = pure Gearbox.report
go "cog-metalgear-operability" [] = do
  root <- repositoryRoot
  findings <- scanPlan root
  pure (if healthy findings then "cog-metalgear-operability: ok" else "cog-metalgear-operability: failed")
go option _ = pure ("usage error: " ++ option)

renderPlan :: String
renderPlan =
  unlines
    [ capabilityName capability ++ ": " ++ capabilityPurpose capability
      | capability <- recoveryPlan
    ]

tag :: Bool -> String
tag True = "ok"
tag False = "failed"

repositoryRoot :: IO FilePath
repositoryRoot = getCurrentDirectory >>= ascend (16 :: Int)
  where
    ascend 0 path = pure path
    ascend remaining path = do
      present <- doesPathExist (path </> ".git")
      if present then pure path else ascend (remaining - 1) (takeDirectory path)
