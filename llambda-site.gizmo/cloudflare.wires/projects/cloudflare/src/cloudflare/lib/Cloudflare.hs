module Cloudflare where

import Folders.Routes

import qualified Cloudflare.Cli as Cli

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> \"--list\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--generate-site", routeArgs = [], routePrecog = "\\s -> \"generated static site in public\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--self-test", routeArgs = [], routePrecog = "\\s -> \"cloudflare self-test pass\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--deploy-cog", routeArgs = [], routePrecog = "\\s -> \"cloudflare deploy cog pass\" `isInfixOf` s" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  []

go :: String -> [String] -> IO String
go "--list" args = Cli.runCloudflareText ("--list" : args)
go "--generate-site" args = Cli.runCloudflareText ("--generate-site" : args)
go "--self-test" args = Cli.runCloudflareText ("--self-test" : args)
go "--deploy-cog" args = Cli.runCloudflareText ("--deploy-cog" : args)
go option args = Cli.runCloudflareText (option : args)
