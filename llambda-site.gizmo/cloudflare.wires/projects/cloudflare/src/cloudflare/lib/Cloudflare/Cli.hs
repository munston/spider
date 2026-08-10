module Cloudflare.Cli where

import Cloudflare.Config
import Cloudflare.Result
import Cloudflare.Site
import Cloudflare.WranglerArgs
import System.Directory
import qualified ReadWriteAndType as RW

runCloudflare :: [String] -> IO Bool
runCloudflare args = do
  result <- runCloudflareResult args
  RW.putStrLn (renderResult result)
  pure (isOk result)

runCloudflareText :: [String] -> IO String
runCloudflareText args = do
  result <- runCloudflareResult args
  let rendered = renderResult result
  if isOk result
    then pure rendered
    else fail rendered

-- helper to run an action in an optional working directory
withOptionalCwd :: [String] -> IO Result -> IO Result
withOptionalCwd (path:[]) action = do
  orig <- getCurrentDirectory
  setCurrentDirectory path
  res <- action
  setCurrentDirectory orig
  pure res
withOptionalCwd _ action = action

runCloudflareResult :: [String] -> IO Result
runCloudflareResult args =
  case args of
    ("--check":rest) -> withOptionalCwd rest checkCloudflare
    ("--check-proforma":rest) -> withOptionalCwd rest checkProforma
    ("--generate-site":rest) -> withOptionalCwd rest generateSite
    ("--deploy-site":rest) -> withOptionalCwd rest deploySite
    ("--verify-site":rest) -> withOptionalCwd rest verifySite
    ("--list-deployments":rest) -> withOptionalCwd rest listDeployments
    ("--deploy-cog":rest) -> withOptionalCwd rest deployCogSite
    ["--self-test"] -> pure selfTest
    ["--list"] -> pure (Ok (unlines availableCommands))
    _ -> pure (Failed (unlines ("Unknown command." : "Available commands:" : map ("  " ++) availableCommands)))

availableCommands :: [String]
availableCommands =
  [ "--check"
  , "--check-proforma"
  , "--generate-site"
  , "--deploy-site"
  , "--verify-site"
  , "--list-deployments"
  , "--deploy-cog"
  , "--self-test"
  , "--list"
  ]

selfTest :: Result
selfTest =
  let cfg = CloudflareConfig
        { cfAccountId = "account"
        , cfApiTokenPresent = True
        , cfProjectName = "llambda"
        , cfProductionBranch = "main"
        , cfPublicUrl = "https://llambda.net/"
        , cfWorkingDirectory = "."
        }
      checks =
        [ isOk (Ok "x")
        , not (isOk (Failed "x"))
        , renderResult (Ok "ready") == "OK: ready"
        , renderResult (Failed "bad") == "ERROR: bad"
        , deployPagesArgs cfg "dist" ==
            [ "pages", "deploy", "dist"
            , "--project-name", "llambda"
            , "--branch", "main"
            , "--commit-dirty=true"
            , "--commit-message", "Ship site from cloudflare.exe"
            ]
        , deploymentListArgs cfg ==
            [ "pages", "deployment", "list"
            , "--project-name", "llambda"
            , "--environment", "production"
            , "--json"
            ]
        ]
  in if and checks
       then Ok "cloudflare self-test pass"
       else Failed "cloudflare self-test failed"
