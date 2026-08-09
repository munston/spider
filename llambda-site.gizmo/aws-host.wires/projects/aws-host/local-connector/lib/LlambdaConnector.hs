module LlambdaConnector where

import LlambdaConnector.Cog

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
  [ VerifiedRoute
      { routeOption = "cog-connector-gearbox",
        routeArgs = [],
        routePrecog = "\\s -> \"connector-cog: ok\" `isInfixOf` s && \"connector-gearbox-coherent: ok\" `isInfixOf` s && \"connector-mock-detected: ok\" `isInfixOf` s"
      }
  ]

routeOptouts :: [RouteOptout]
routeOptouts = []

go :: String -> [String] -> IO String
go "cog-connector-gearbox" [] = connectorCogReport
go "cog-connector-gearbox" _ = pure "cog-connector-gearbox expects no arguments"
go option _ = fail ("unknown llambda connector option: " ++ option)
