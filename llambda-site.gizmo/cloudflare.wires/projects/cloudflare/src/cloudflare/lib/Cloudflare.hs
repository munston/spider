module Cloudflare where

import Folders.Routes

import qualified Cloudflare.Cli as Cli
import qualified Cloudflare.Cog as Cog

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> \"--list\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--generate-site", routeArgs = [], routePrecog = "\\s -> \"generated static site in public\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--self-test", routeArgs = [], routePrecog = "\\s -> \"cloudflare self-test pass\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--deploy-cog", routeArgs = [], routePrecog = "\\s -> \"cloudflare deploy cog pass\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "cog-site-behavior", routeArgs = [], routePrecog = "\\s -> \"llambda-site-behavior-cog:ok\" `isInfixOf` s && \"gear-count:11\" `isInfixOf` s" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout { routeOptoutOption = "--check", routeOptoutReason = "requires a live Cloudflare credential; deployment behavior is covered by --deploy-cog and cog-site-behavior" }
  , RouteOptout { routeOptoutOption = "--check-proforma", routeOptoutReason = "filesystem validation is exercised as a deployment seam in cog-site-behavior" }
  , RouteOptout { routeOptoutOption = "--deploy-site", routeOptoutReason = "mutates production; the deliberate live acceptance route is --deploy-cog" }
  , RouteOptout { routeOptoutOption = "--verify-site", routeOptoutReason = "network verification is exercised by --deploy-cog after deployment" }
  , RouteOptout { routeOptoutOption = "--list-deployments", routeOptoutReason = "requires a live Cloudflare credential and has no deterministic local result" }
  ]

go :: String -> [String] -> IO String
go "--list" args = Cli.runCloudflareText ("--list" : args)
go "--generate-site" args = Cli.runCloudflareText ("--generate-site" : args)
go "--self-test" args = Cli.runCloudflareText ("--self-test" : args)
go "--deploy-cog" args = Cli.runCloudflareText ("--deploy-cog" : args)
go "cog-site-behavior" [] = Cog.runSiteBehaviorCog
go "cog-site-behavior" _ = fail "cog-site-behavior expects no arguments"
go option args = Cli.runCloudflareText (option : args)
