module Metalgear where

import Data.List
import qualified Metalgear.Gearbox as Gearbox
import Metalgear.Model
import Metalgear.Scan
-- Qualified rather than open: Spoons.Recovery exports `tag`, and so does this
-- module, so an open import makes every use of `tag` here ambiguous.
import qualified Spoons.Recovery as Recovery
import Spoons.Surface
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
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"plan\",\"check\",\"cog-metalgear-plan\",\"cog-metalgear-gearbox\",\"cog-metalgear-sporks\"]" },
    VerifiedRoute { routeOption = "cog-metalgear-plan", routeArgs = [], routePrecog = "\\s -> \"cog-metalgear-plan: ok\" `isInfixOf` s && \"capabilities: 6\" `isInfixOf` s" },
    VerifiedRoute { routeOption = "cog-metalgear-gearbox", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"metalgear-gearbox: ok\",\"gear-count: 5\",\"capability-count: 6\",\"mutation-detected: ok\",\"evidence-operable: ok\",\"atomic-recovery: ok\",\"fallback-operable: ok\"]" },
    VerifiedRoute { routeOption = "cog-metalgear-operability", routeArgs = [], routePrecog = "\\s -> s == \"cog-metalgear-operability: ok\"" },
    VerifiedRoute { routeOption = "cog-metalgear-sporks", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"cog-metalgear-sporks: ok\",\"landing/target: ok\",\"landing/fallback: ok\",\"planning/target: ok\",\"planning/fallback: ok\"]" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout { routeOptoutOption = "check", routeOptoutReason = "reads implementation evidence across gadget boundaries" }
  ]

go :: String -> [String] -> IO String
go "--list" [] = pure (show ["plan", "check", "cog-metalgear-plan", "cog-metalgear-gearbox", "cog-metalgear-operability", "cog-metalgear-sporks"])
go "plan" [] = pure renderPlan
go "check" [root] = renderFindings <$> scanPlan root
go "cog-metalgear-plan" [] = pure ("cog-metalgear-plan: " ++ tag (length recoveryPlan == 6) ++ "\ncapabilities: " ++ show (length recoveryPlan))
go "cog-metalgear-gearbox" [] = repositoryRoot >>= Gearbox.report
go "cog-metalgear-operability" [] = do
  root <- repositoryRoot
  findings <- scanPlan root
  atomic <- Recovery.atomicRecoveryCog
  fallback <- Recovery.fallbackSurvivesMissingTargets
  pure (if healthy findings && atomic && fallback then "cog-metalgear-operability: ok" else "cog-metalgear-operability: failed")
go "cog-metalgear-sporks" [] = do
  root <- repositoryRoot
  results <- concat <$> mapM (probeSpork root) sporks
  pure (unlines (("cog-metalgear-sporks: " ++ tag (all snd results)) : map render results))
  where
    render (name, ok) = name ++ ": " ++ tag ok
go option _ = fail ("usage error: " ++ option)

probeSpork :: FilePath -> Spork -> IO [(String, Bool)]
probeSpork root spork = do
  let args = [sporkProbeOption spork]
  target <- Recovery.runSporkTarget root (sporkName spork) args
  fallback <- Recovery.runSporkFallback root (sporkName spork) args
  pure
    [ (sporkName spork ++ "/target", sporkExpected spork `isInfixOf` target),
      (sporkName spork ++ "/fallback", sporkExpected spork `isInfixOf` fallback)
    ]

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
