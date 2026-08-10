module Main where

import AwsSimpleInstanceManager
import Control.Exception
import System.Directory
import System.Environment
import System.FilePath
import qualified ReadWriteAndType as RW

main :: IO ()
main = do
  maybeConfigPath <- lookupEnv "AWS_HOST_CONFIG"
  configPath <- resolveConfigPath maybeConfigPath
  RW.putStrLn ("AWS shim config path: " ++ configPath)
  env <- loadAwsEnv configPath
  maybeImageId <- lookupEnv "AWS_HOST_AMI"
  instanceType <- maybe "t3.nano" id <$> lookupEnv "AWS_HOST_INSTANCE_TYPE"
  securityGroupName <- maybe "aws-host-proof-sg" id <$> lookupEnv "AWS_HOST_SECURITY_GROUP"
  keyName <- maybe "aws-host-proof-key" id <$> lookupEnv "AWS_HOST_KEY_NAME"
  hostName <- maybe "aws-host-proof" id <$> lookupEnv "AWS_HOST_NAME"
  keepRunning <- maybe False isTruthy <$> lookupEnv "AWS_HOST_KEEP_RUNNING"
  imageId <- maybe (resolveDefaultAmi env) pure maybeImageId
  RW.putStrLn ("launch AMI: " ++ imageId)
  securityGroup <- ensureSecurityGroup env securityGroupName
  _ <- allowTcp env securityGroup (tcpPort 22)
  _ <- ensureKey env keyName
  if keepRunning
    then do
      host <- createHost env (mkHostSpec hostName imageId instanceType securityGroupName keyName)
      RW.putStrLn ("created host: " ++ show host)
      status <- describeHost env host
      RW.putStrLn ("host status: " ++ show status)
      address <- hostPublicAddress env host
      RW.putStrLn ("host address: " ++ address)
      RW.putStrLn "keeping instance running"
    else bracket
      (createHost env (mkHostSpec hostName imageId instanceType securityGroupName keyName))
      (terminateHost env)
      (\host -> do
        RW.putStrLn ("created host: " ++ show host)
        status <- describeHost env host
        RW.putStrLn ("host status: " ++ show status)
        address <- hostPublicAddress env host
        RW.putStrLn ("host address: " ++ address)
      )

resolveConfigPath :: Maybe FilePath -> IO FilePath
resolveConfigPath maybeConfigPath =
  case maybeConfigPath of
    Just configPath -> pure configPath
    Nothing -> do
      let defaultConfigPath = "aws-host.json"
      hasDefaultConfig <- doesFileExist defaultConfigPath
      if hasDefaultConfig
        then pure defaultConfigPath
        else writeFallbackConfig

writeFallbackConfig :: IO FilePath
writeFallbackConfig = do
  maybeAwsRegion <- lookupEnv "AWS_REGION"
  maybeDefaultRegion <- lookupEnv "AWS_DEFAULT_REGION"
  tempDir <- getTemporaryDirectory
  let regionName =
        case maybeAwsRegion of
          Just value -> value
          Nothing -> maybe "us-east-1" id maybeDefaultRegion
      configPath = tempDir </> "aws-host-generated.json"
      configText = unlines
        [ "{"
        , "  \"region\": " ++ show regionName
        , "}"
        ]
  RW.writeFileTextAs configPath configText
  pure configPath

isTruthy :: String -> Bool
isTruthy value =
  value `elem` ["1", "true", "TRUE", "yes", "YES", "on", "ON"]
