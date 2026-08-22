module Spock where

import Spock.Cog
import Spock.Generate
import qualified Spock.Gearbox as Gearbox
import Spock.Model
import Spock.Remodularize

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
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"forge\",\"verbatim\",\"verbatim-gizmo\",\"standalone\",\"remodularize\",\"cog-spock-forge\",\"cog-spock-standalone\",\"cog-spock-reject-drift\",\"cog-spock-reject-go-is-drift\",\"cog-spock-route-formatting\",\"cog-spock-reject-manifest\",\"cog-spock-gearbox\",\"cog-spock-remodularize\"]" },
    VerifiedRoute { routeOption = "cog-spock-forge", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-forge: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-standalone", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-standalone: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-reject-drift", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-reject-drift: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-reject-go-is-drift", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-reject-go-is-drift: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-route-formatting", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-route-formatting: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-reject-manifest", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-reject-manifest: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-gearbox", routeArgs = [], routePrecog = "\\s -> all (`isInfixOf` s) [\"spock-gearbox: ok\",\"gear-count: 4\",\"mock-detected: ok\"]" },
    VerifiedRoute { routeOption = "cog-spock-remodularize", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-remodularize: ok\"" },
    VerifiedRoute { routeOption = "cog-spock-reject-remodularize", routeArgs = [], routePrecog = "\\s -> s == \"cog-spock-reject-remodularize: ok\"" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout { routeOptoutOption = "forge", routeOptoutReason = "creates a separate fallback gizmo after go-is cog parity validation" },
    RouteOptout { routeOptoutOption = "verbatim", routeOptoutReason = "uses any target wires root itself as the initial fallback source" },
    RouteOptout { routeOptoutOption = "verbatim-gizmo", routeOptoutReason = "copies any gizmo while preserving its internal graph and unrelated junctions" },
    RouteOptout { routeOptoutOption = "standalone", routeOptoutReason = "cuts only the predecessor pairing edge and renders the fallback as the next replacement" },
    RouteOptout { routeOptoutOption = "remodularize", routeOptoutReason = "peels named helpers from a god module into a new gadget gizmo" }
  ]

go :: String -> [String] -> IO String
go "--list" [] = pure (show ["forge", "verbatim", "verbatim-gizmo", "standalone", "remodularize", "cog-spock-forge", "cog-spock-standalone", "cog-spock-reject-drift", "cog-spock-reject-go-is-drift", "cog-spock-route-formatting", "cog-spock-reject-manifest", "cog-spock-gearbox", "cog-spock-remodularize", "cog-spock-reject-remodularize"])
go "forge" [target, fallback, output, name] = renderResult <$> forgeSpork (SporkContract name target fallback output)
go "verbatim" [target, output, name] = renderResult <$> forgeSpork (verbatimFallback name target output)
go "verbatim-gizmo" [target, output, name] = renderResult <$> forgeGizmoVerbatim (GizmoContract name target output)
go "standalone" [source, output, name] = renderResult <$> renderStandalone source output name
go "remodularize" args = either fail (fmap renderRemodularize . remodularize) (parseRemodularize args)
go "cog-spock-forge" [] = cogForge
go "cog-spock-standalone" [] = cogStandalone
go "cog-spock-reject-drift" [] = cogRejectDrift
go "cog-spock-reject-go-is-drift" [] = cogRejectGoIsDrift
go "cog-spock-route-formatting" [] = cogRouteFormatting
go "cog-spock-reject-manifest" [] = cogRejectManifest
go "cog-spock-gearbox" [] = pure Gearbox.report
go "cog-spock-remodularize" [] = cogRemodularize
go "cog-spock-reject-remodularize" [] = cogRejectRemodularize
go option _ = fail ("usage error: " ++ option)

parseRemodularize :: [String] -> Either String RemodularizeContract
parseRemodularize (source : target : output : name : rest) =
  let (authority, consumer, selectors) = takeHostFlags rest
   in if null selectors
        then Left "spock: remodularize needs at least one selector"
        else
          Right
            RemodularizeContract
              { remSourceFile = source,
                remTargetModule = target,
                remOutputRoot = output,
                remGadgetName = name,
                remSelectors = selectors,
                remHostAuthority = authority,
                remHostGadget = consumer
              }
parseRemodularize _ =
  Left "usage: spock remodularize <source.hs> <Target.Module> <output-root> <gadget-name> <selector> [<selector>...] [--host-authority FILE --host-gadget NAME]"

takeHostFlags :: [String] -> (Maybe FilePath, Maybe String, [String])
takeHostFlags tokens = goFlags tokens Nothing Nothing []
  where
    goFlags ("--host-authority" : value : rest) _ consumer selectors =
      goFlags rest (Just value) consumer selectors
    goFlags ("--host-gadget" : value : rest) authority _ selectors =
      goFlags rest authority (Just value) selectors
    goFlags (token : rest) authority consumer selectors =
      goFlags rest authority consumer (selectors ++ [token])
    goFlags [] authority consumer selectors = (authority, consumer, selectors)

renderRemodularize :: RemodularizeResult -> String
renderRemodularize result =
  unlines
    [ "spock: ok",
      "name: " ++ remResultName result,
      "extracted-gadget: " ++ remResultGizmo result,
      "authority: " ++ remResultAuthority result,
      "manifest: " ++ remResultManifest result,
      "module: " ++ remResultModule result,
      "moved: " ++ unwords (remResultMoved result)
    ]

renderResult :: SporkResult -> String
renderResult result =
  unlines
    [ "spock: ok",
      "name: " ++ resultName result,
      "fallback-gizmo: " ++ resultFallbackGizmo result,
      "authority: " ++ resultAuthority result,
      "manifest: " ++ resultManifest result
    ]