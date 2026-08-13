module Spock where

import Spock.Cog
import Spock.Generate
import qualified Spock.Gearbox as Gearbox
import Spock.Model
import Spock.PatchRecovery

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
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"forge\",\"verbatim\",\"verbatim-gizmo\",\"standalone\",\"cog-spock-forge\",\"cog-spock-standalone\",\"cog-spock-reject-drift\",\"cog-spock-reject-go-is-drift\",\"cog-spock-route-formatting\",\"cog-spock-reject-manifest\",\"cog-spock-gearbox\"]" },
    VerifiedRoute { routeOption = "cog-spock-forge", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-forge: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-standalone", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-standalone: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-reject-drift", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-reject-drift: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-reject-go-is-drift", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-reject-go-is-drift: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-route-formatting", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-route-formatting: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-reject-manifest", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-reject-manifest: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-gearbox", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"spock-gearbox: ok\",\"gear-count: 5\",\"mock-detected: ok\"]" },
    VerifiedRoute { routeOption = "recover-patch", routeArgs = ["repo", "old-base", "patch", "current", "output"], routePrecog = "\\s -> all (`isInfixOf` s) [\"spock recover: ok\",\"classification:\"]" },
    VerifiedRoute { routeOption = "cog-spock-recover-patch", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-recover-patch: ok\"" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout { routeOptoutOption = "forge", routeOptoutReason = "creates a separate fallback gizmo after go-is cog parity validation" },
    RouteOptout { routeOptoutOption = "verbatim", routeOptoutReason = "uses any target wires root itself as the initial fallback source" },
    RouteOptout { routeOptoutOption = "verbatim-gizmo", routeOptoutReason = "copies any gizmo while preserving its internal graph and unrelated junctions" },
    RouteOptout { routeOptoutOption = "standalone", routeOptoutReason = "cuts only the predecessor pairing edge and renders the fallback as the next replacement" }
  ]

go :: String -> [String] -> IO String
go "--list" [] = pure (show ["forge", "verbatim", "verbatim-gizmo", "standalone", "recover-patch", "cog-spock-forge", "cog-spock-standalone", "cog-spock-reject-drift", "cog-spock-reject-go-is-drift", "cog-spock-route-formatting", "cog-spock-reject-manifest", "cog-spock-gearbox", "cog-spock-recover-patch"])
go "forge" [target, fallback, output, name] = renderResult <$> forgeSpork (SporkContract name target fallback output)
go "verbatim" [target, output, name] = renderResult <$> forgeSpork (verbatimFallback name target output)
go "verbatim-gizmo" [target, output, name] = renderResult <$> forgeGizmoVerbatim (GizmoContract name target output)
go "standalone" [source, output, name] = renderResult <$> renderStandalone source output name
go "recover-patch" [repository, oldBase, patch, current, output] = renderRecovery <$> recoverPatch repository oldBase patch current output
go "cog-spock-forge" [] = cogForge
go "cog-spock-standalone" [] = cogStandalone
go "cog-spock-reject-drift" [] = cogRejectDrift
go "cog-spock-reject-go-is-drift" [] = cogRejectGoIsDrift
go "cog-spock-route-formatting" [] = cogRouteFormatting
go "cog-spock-reject-manifest" [] = cogRejectManifest
go "cog-spock-gearbox" [] = pure Gearbox.report
go "cog-spock-recover-patch" [] = cogRecoverPatch
go option _ = fail ("usage error: " ++ option)

renderResult :: SporkResult -> String
renderResult result =
  unlines
    [ "spock: ok",
      "name: " ++ resultName result,
      "fallback-gizmo: " ++ resultFallbackGizmo result,
      "authority: " ++ resultAuthority result,
      "manifest: " ++ resultManifest result
    ]
