module Merlin where

import Data.List
import Merlin.Cog
import Merlin.Report
import Merlin.Scan
import Merlin.Types

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute
      { routeOption = "cog-merlin-self-test",
        routeArgs = [],
        routePrecog = "\\s -> \"cog-merlin-self-test: ok\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-shallow-dexter-fixture",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-shallow-dexter-fixture: ok\" `isInfixOf` s && \"shallow-dexter-submit-ok: ok\" `isInfixOf` s && \"shallow-dexter-submit: 2\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-shallow-dexter-live",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-shallow-dexter-live: ok\" `isInfixOf` s && \"shallow-dexter-submit-ok: ok\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-shielding-scan-clean",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-shielding-scan-clean: ok\" `isInfixOf` s && \"import-shielding-clear: ok\" `isInfixOf` s && \"export-shielding-clear: ok\" `isInfixOf` s && \"import-shielding: 0\" `isInfixOf` s && \"export-shielding: 0\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-shielding-guards-live",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-shielding-guards-live: ok\" `isInfixOf` s && \"shielding-guards-ok: ok\" `isInfixOf` s && \"shielding-guard-bypass: 0\" `isInfixOf` s && \"shielding-guard-missing: 0\" `isInfixOf` s && \"shielding-gear-floor: 4\" `isInfixOf` s && \"shielding-gear-count-ok: ok\" `isInfixOf` s && \"shielding-gear-coherency: 0\" `isInfixOf` s && \"shielding-gear-coherency-ok: ok\" `isInfixOf` s && \"shielding-mock-detected: ok\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-shielding-contract-live",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-shielding-contract-live: ok\" `isInfixOf` s && \"contract-ok: ok\" `isInfixOf` s && \"import-shielding: rejected\" `isInfixOf` s && \"export-shielding: rejected\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-shielding-scan-gizmos",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-shielding-scan-gizmos: ok\" `isInfixOf` s && \"import-shielding-clear: ok\" `isInfixOf` s && \"export-shielding-clear: ok\" `isInfixOf` s && \"import-shielding: 0\" `isInfixOf` s && \"export-shielding: 0\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-foreign-root-live",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-foreign-root-live: ok\" `isInfixOf` s && \"foreign-root-ok: ok\" `isInfixOf` s && \"foreign-root: 0\" `isInfixOf` s && \"foreign-root-scratchpad: 0\" `isInfixOf` s && \"foreign-root-gear-coherency: 0\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-committed-root-live",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-committed-root-live: ok\" `isInfixOf` s && \"committed-root-ok: ok\" `isInfixOf` s && \"committed-foreign-root: 0\" `isInfixOf` s && \"committed-foreign-root-scratchpad: 0\" `isInfixOf` s && \"committed-root-gear-coherency: 0\" `isInfixOf` s"
      }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout
      { routeOptoutOption = "--scan",
        routeOptoutReason = "filesystem scan over arbitrary roots; verified via cog-shielding and cog-shallow-dexter routes"
      },
    RouteOptout
      { routeOptoutOption = "scan",
        routeOptoutReason = "filesystem scan over arbitrary roots; verified via cog-shielding and cog-shallow-dexter routes"
      }
  ]

go :: String -> [String] -> IO String
go "--list" [] =
  pure
    ( show
        [ "--list",
          "--scan",
          "scan",
          "cog-merlin-self-test",
          "cog-shallow-dexter-fixture",
          "cog-shallow-dexter-live",
          "cog-shielding-scan-clean",
          "cog-shielding-guards-live",
          "cog-shielding-contract-live",
          "cog-shielding-scan-gizmos",
          "cog-foreign-root-live",
          "cog-committed-root-live"
        ]
    )
go "--list" _ = pure "--list expects no arguments"
go "--scan" (path : rest) = do
  report <- scanPath path
  let rendered = renderReport report
  if ("--fail-on-error" `elem` rest && hasErrors report) || ("--fail-on-warning" `elem` rest && hasWarnings report) || ("--fail-on-issues" `elem` rest && hasWarnings report)
    then fail rendered
    else pure rendered
go "scan" args = go "--scan" args
go "cog-merlin-self-test" [] = cogMerlinSelfTest
go "cog-merlin-self-test" _ = pure "cog-merlin-self-test expects no arguments"
go "cog-shallow-dexter-fixture" [] = cogShallowDexterFixture
go "cog-shallow-dexter-fixture" _ = pure "cog-shallow-dexter-fixture expects no arguments"
go "cog-shallow-dexter-live" [] = cogShallowDexterLive
go "cog-shallow-dexter-live" _ = pure "cog-shallow-dexter-live expects no arguments"
go "cog-shielding-scan-clean" [] = cogShieldingScanClean
go "cog-shielding-scan-clean" _ = pure "cog-shielding-scan-clean expects no arguments"
go "cog-shielding-guards-live" [] = cogShieldingGuardsLive
go "cog-shielding-guards-live" _ = pure "cog-shielding-guards-live expects no arguments"
go "cog-shielding-contract-live" [] = cogShieldingContractLive
go "cog-shielding-contract-live" _ = pure "cog-shielding-contract-live expects no arguments"
go "cog-shielding-scan-gizmos" [] = cogShieldingScanGizmos
go "cog-shielding-scan-gizmos" _ = pure "cog-shielding-scan-gizmos expects no arguments"
go "cog-foreign-root-live" [] = cogForeignRootLive
go "cog-foreign-root-live" _ = pure "cog-foreign-root-live expects no arguments"
go "cog-committed-root-live" [] = cogCommittedRootLive
go "cog-committed-root-live" _ = pure "cog-committed-root-live expects no arguments"
go option _ = fail ("unknown merlin option: " ++ option)