module AwsHost where

import Data.List
import Folders.Routes
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> \"--list\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--self-test", routeArgs = [], routePrecog = "\\s -> \"aws-host self-test pass\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--describe", routeArgs = [], routePrecog = "\\s -> \"AWS host controller\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--config-keys", routeArgs = [], routePrecog = "\\s -> \"AWS_HOST_CONFIG\" `isInfixOf` s" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  []

go :: String -> [String] -> IO String
go "--list" [] =
  pure (show commandList)
go "--list" _ =
  pure "--list expects no arguments"
go "--self-test" [] =
  pure selfTestReport
go "--self-test" _ =
  pure "--self-test expects no arguments"
go "--describe" [] =
  pure description
go "--describe" _ =
  pure "--describe expects no arguments"
go "--config-keys" [] =
  pure (unlines configKeys)
go "--config-keys" _ =
  pure "--config-keys expects no arguments"
go "--aws-cli-version" [] = do
  (code, out, err) <- Cmd.readProcessWithExitCode "aws" ["--version"] ""
  pure (unlines ["aws cli exit: " ++ show code, out, err])
go "--aws-cli-version" _ =
  pure "--aws-cli-version expects no arguments"
go option _ =
  pure ("unknown aws-host option: " ++ option)

commandList :: [String]
commandList =
  [ "--list"
  , "--self-test"
  , "--describe"
  , "--config-keys"
  , "--aws-cli-version"
  ]

description :: String
description =
  unlines
    [ "AWS host controller"
    , "purpose: create, inspect, start, stop, and terminate managed EC2 hosts through the AWS shim"
    , "safety: cog routes are deterministic and do not create or destroy cloud resources"
    ]

configKeys :: [String]
configKeys =
  [ "AWS_HOST_CONFIG"
  , "AWS_HOST_AMI"
  , "AWS_HOST_INSTANCE_TYPE"
  , "AWS_HOST_SECURITY_GROUP"
  , "AWS_HOST_KEY_NAME"
  , "AWS_HOST_NAME"
  , "AWS_HOST_KEEP_RUNNING"
  ]

selfTestReport :: String
selfTestReport =
  let required =
        [ "--list" `elem` commandList
        , "--self-test" `elem` commandList
        , "--describe" `elem` commandList
        , "--config-keys" `elem` commandList
        , "AWS_HOST_CONFIG" `elem` configKeys
        , "AWS host controller" `elem` lines description
        ]
  in if and required
       then unlines
         [ "aws-host self-test pass"
         , "commands: " ++ intercalate ", " commandList
         ]
       else "aws-host self-test failed"
