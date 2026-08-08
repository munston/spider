{-# LANGUAGE OverloadedStrings #-}
module AwsSimpleInstanceManager where

import Control.Applicative
import Control.Exception
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Maybe
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.Info
import System.Process

data AwsEnv =
  AwsEnv
    { awsRegionName :: String
    , awsConfigPath :: FilePath
    }

data HostSpec =
  HostSpec
    { hostName0 :: String
    , hostImage0 :: String
    , hostInstanceType0 :: String
    , hostSecurityGroupName0 :: String
    , hostKeyName0 :: String
    , hostRootVolumeGb0 :: Maybe Int
    }
  deriving (Eq, Show)

newtype Port = Port Int
  deriving (Eq, Ord, Show)

data SecurityGroup =
  SecurityGroup
    { securityGroupId0 :: String
    , securityGroupName0 :: String
    , securityGroupVpcId0 :: String
    }
  deriving (Eq, Show)

data Key =
  Key
    { keyName0 :: String
    , keyPath0 :: FilePath
    }
  deriving (Eq, Show)

data Host =
  Host
    { hostId0 :: String
    , hostSpecRef :: HostSpec
    , hostAddress0 :: Maybe String
    , hostState0 :: String
    }
  deriving (Eq, Show)

data HostStatus =
  HostStatus
    { hostStatusId :: String
    , hostStatusState :: String
    , hostStatusPublicAddress :: Maybe String
    }
  deriving (Eq, Show)

data AwsConfigFile =
  AwsConfigFile
    { configRegion :: String
    , configAccessKeyId :: Maybe String
    , configSecretAccessKey :: Maybe String
    , configSessionToken :: Maybe String
    , configCredentialsFile :: Maybe FilePath
    , configCredentialsKey :: Maybe String
    }

instance Aeson.FromJSON AwsConfigFile where
  parseJSON =
    Aeson.withObject "AwsConfigFile" $ \obj ->
      AwsConfigFile
        <$> obj Aeson..: "region"
        <*> obj Aeson..:? "accessKeyId"
        <*> obj Aeson..:? "secretAccessKey"
        <*> obj Aeson..:? "sessionToken"
        <*> obj Aeson..:? "credentialsFile"
        <*> obj Aeson..:? "credentialsKey"

newtype GetParameterResponse =
  GetParameterResponse String

instance Aeson.FromJSON GetParameterResponse where
  parseJSON =
    Aeson.withObject "GetParameterResponse" $ \obj -> do
      parameter <- obj Aeson..: "Parameter"
      GetParameterResponse <$> parameter Aeson..: "Value"

newtype DescribeVpcsResponse =
  DescribeVpcsResponse [Vpc]

instance Aeson.FromJSON DescribeVpcsResponse where
  parseJSON =
    Aeson.withObject "DescribeVpcsResponse" $ \obj ->
      DescribeVpcsResponse <$> obj Aeson..:? "Vpcs" Aeson..!= []

newtype Vpc =
  Vpc String

instance Aeson.FromJSON Vpc where
  parseJSON =
    Aeson.withObject "Vpc" $ \obj ->
      Vpc <$> obj Aeson..: "VpcId"

newtype DescribeSecurityGroupsResponse =
  DescribeSecurityGroupsResponse [SecurityGroup]

instance Aeson.FromJSON DescribeSecurityGroupsResponse where
  parseJSON =
    Aeson.withObject "DescribeSecurityGroupsResponse" $ \obj ->
      DescribeSecurityGroupsResponse <$> obj Aeson..:? "SecurityGroups" Aeson..!= []

instance Aeson.FromJSON SecurityGroup where
  parseJSON =
    Aeson.withObject "SecurityGroup" $ \obj ->
      SecurityGroup
        <$> obj Aeson..: "GroupId"
        <*> obj Aeson..: "GroupName"
        <*> obj Aeson..: "VpcId"

newtype CreateSecurityGroupResponse =
  CreateSecurityGroupResponse String

instance Aeson.FromJSON CreateSecurityGroupResponse where
  parseJSON =
    Aeson.withObject "CreateSecurityGroupResponse" $ \obj ->
      CreateSecurityGroupResponse <$> obj Aeson..: "GroupId"

newtype DescribeKeyPairsResponse =
  DescribeKeyPairsResponse [Aeson.Value]

instance Aeson.FromJSON DescribeKeyPairsResponse where
  parseJSON =
    Aeson.withObject "DescribeKeyPairsResponse" $ \obj ->
      DescribeKeyPairsResponse <$> obj Aeson..:? "KeyPairs" Aeson..!= []

newtype CreateKeyPairResponse =
  CreateKeyPairResponse String

instance Aeson.FromJSON CreateKeyPairResponse where
  parseJSON =
    Aeson.withObject "CreateKeyPairResponse" $ \obj ->
      CreateKeyPairResponse <$> obj Aeson..: "KeyMaterial"

newtype RunInstancesResponse =
  RunInstancesResponse [Instance]

instance Aeson.FromJSON RunInstancesResponse where
  parseJSON =
    Aeson.withObject "RunInstancesResponse" $ \obj ->
      RunInstancesResponse <$> obj Aeson..:? "Instances" Aeson..!= []

newtype DescribeInstancesResponse =
  DescribeInstancesResponse [Reservation]

instance Aeson.FromJSON DescribeInstancesResponse where
  parseJSON =
    Aeson.withObject "DescribeInstancesResponse" $ \obj ->
      DescribeInstancesResponse <$> obj Aeson..:? "Reservations" Aeson..!= []

newtype Reservation =
  Reservation [Instance]

instance Aeson.FromJSON Reservation where
  parseJSON =
    Aeson.withObject "Reservation" $ \obj ->
      Reservation <$> obj Aeson..:? "Instances" Aeson..!= []

data Instance =
  Instance
    { instanceId1 :: String
    , instanceState1 :: String
    , instancePublicDnsName1 :: Maybe String
    , instancePublicIpAddress1 :: Maybe String
    }

instance Aeson.FromJSON Instance where
  parseJSON =
    Aeson.withObject "Instance" $ \obj -> do
      maybeState <- obj Aeson..:? "State"
      stateName <-
        case maybeState of
          Just (Aeson.Object state) -> state Aeson..:? "Name" Aeson..!= "unknown"
          _ -> pure "unknown"
      Instance
        <$> obj Aeson..: "InstanceId"
        <*> pure stateName
        <*> obj Aeson..:? "PublicDnsName"
        <*> obj Aeson..:? "PublicIpAddress"

mkHostSpec :: String -> String -> String -> String -> String -> HostSpec
mkHostSpec name image instanceType securityGroupName keyName =
  mkHostSpecWithRootVolume name image instanceType securityGroupName keyName Nothing

mkHostSpecWithRootVolume :: String -> String -> String -> String -> String -> Maybe Int -> HostSpec
mkHostSpecWithRootVolume name image instanceType securityGroupName keyName rootVolumeGb =
  HostSpec
    { hostName0 = name
    , hostImage0 = image
    , hostInstanceType0 = instanceType
    , hostSecurityGroupName0 = securityGroupName
    , hostKeyName0 = keyName
    , hostRootVolumeGb0 = rootVolumeGb
    }

tcpPort :: Int -> Port
tcpPort = Port

loadAwsEnv :: FilePath -> IO AwsEnv
loadAwsEnv configPath = do
  configFile <- either fail pure =<< Aeson.eitherDecodeFileStrict' configPath
  applyDiscoveryOverrides configFile
  pure
    AwsEnv
      { awsRegionName = configRegion configFile
      , awsConfigPath = configPath
      }

resolveDefaultAmi :: AwsEnv -> IO String
resolveDefaultAmi env = do
  GetParameterResponse value <-
    awsJson env
      [ "ssm"
      , "get-parameter"
      , "--name"
      , defaultAmiParameterName
      ]
  pure value

ensureSecurityGroup :: AwsEnv -> String -> IO SecurityGroup
ensureSecurityGroup env groupName = do
  defaultVpcId <- getDefaultVpcId env
  existing <- findSecurityGroup env defaultVpcId groupName
  case existing of
    Just securityGroup -> pure securityGroup
    Nothing -> do
      createResult <-
        awsJsonEither env
          [ "ec2"
          , "create-security-group"
          , "--group-name"
          , groupName
          , "--description"
          , "aws-host managed security group " ++ groupName
          , "--vpc-id"
          , defaultVpcId
          ]
      groupId <-
        case createResult of
          Right (CreateSecurityGroupResponse newGroupId) -> pure newGroupId
          Left message
            | isDuplicateSecurityGroupError message -> do
                found <- findSecurityGroup env defaultVpcId groupName
                maybe (fail message) (pure . securityGroupId0) found
            | otherwise -> fail message
      pure
        SecurityGroup
          { securityGroupId0 = groupId
          , securityGroupName0 = groupName
          , securityGroupVpcId0 = defaultVpcId
          }

allowTcp :: AwsEnv -> SecurityGroup -> Port -> IO SecurityGroup
allowTcp env securityGroup (Port portNumber) = do
  ingressResult <-
    awsNoJsonEither env
      [ "ec2"
      , "authorize-security-group-ingress"
      , "--group-id"
      , securityGroupId0 securityGroup
      , "--protocol"
      , "tcp"
      , "--port"
      , show portNumber
      , "--cidr"
      , "0.0.0.0/0"
      ]
  case ingressResult of
    Right _ -> pure securityGroup
    Left message
      | isDuplicatePermissionError message -> pure securityGroup
      | otherwise -> fail message

ensureKey :: AwsEnv -> String -> IO Key
ensureKey env keyName = do
  keyPath <- keyMaterialPath keyName
  existing <- findKey env keyName
  case existing of
    Just key -> do
      hasLocalMaterial <- doesFileExist keyPath
      if hasLocalMaterial
        then do
          restrictPrivateKeyFile keyPath
          pure key { keyPath0 = keyPath }
        else fail ("Key pair exists in AWS but private key is not available locally. Choose a new key name: " ++ keyName)
    Nothing -> do
      CreateKeyPairResponse keyMaterial <-
        awsJson env
          [ "ec2"
          , "create-key-pair"
          , "--key-name"
          , keyName
          ]
      createDirectoryIfMissing True (keyDirectory keyPath)
      writeFile keyPath keyMaterial
      restrictPrivateKeyFile keyPath
      pure
        Key
          { keyName0 = keyName
          , keyPath0 = keyPath
          }

restrictPrivateKeyFile :: FilePath -> IO ()
restrictPrivateKeyFile path
  | os == "mingw32" = pure ()
  | otherwise = do
      (code, _stdoutText, stderrText) <- readProcessWithExitCode "chmod" ["600", path] ""
      case code of
        ExitSuccess -> pure ()
        ExitFailure _ -> fail ("Unable to restrict private key permissions: " ++ stderrText)

createHost :: AwsEnv -> HostSpec -> IO Host
createHost env spec = do
  defaultVpcId <- getDefaultVpcId env
  securityGroup <-
    maybe
      (fail ("Security group not found: " ++ hostSecurityGroupName0 spec))
      pure
      =<< findSecurityGroup env defaultVpcId (hostSecurityGroupName0 spec)
  imageId <- resolveImageId env spec
  RunInstancesResponse instances <-
    awsJson env
      ( [ "ec2"
        , "run-instances"
        , "--image-id"
        , imageId
        , "--instance-type"
        , hostInstanceType0 spec
        , "--key-name"
        , hostKeyName0 spec
        , "--security-group-ids"
        , securityGroupId0 securityGroup
        , "--tag-specifications"
        , instanceTagSpecification spec
        ]
          ++ rootBlockDeviceArgs spec
      )
  instanceId <-
    maybe
      (fail "RunInstances succeeded but returned no instance.")
      (pure . instanceId1)
      (listToMaybe instances)
  let provisionalHost =
        Host
          { hostId0 = instanceId
          , hostSpecRef = spec
          , hostAddress0 = Nothing
          , hostState0 = "pending"
          }
  waitForInstanceRunning env instanceId `onException` terminateHost env provisionalHost
  describeResult <- describeHost env provisionalHost
  pure
    Host
      { hostId0 = hostStatusId describeResult
      , hostSpecRef = spec
      , hostAddress0 = hostStatusPublicAddress describeResult
      , hostState0 = hostStatusState describeResult
      }

describeHost :: AwsEnv -> Host -> IO HostStatus
describeHost env host = describeHostId env (hostId0 host)

describeHostId :: AwsEnv -> String -> IO HostStatus
describeHostId env instanceId = do
  instanceDetails <- describeInstance env instanceId
  pure (hostStatusFromInstance instanceDetails)

startHost :: AwsEnv -> String -> IO HostStatus
startHost env instanceId = do
  _ <-
    awsNoJson env
      [ "ec2"
      , "start-instances"
      , "--instance-ids"
      , instanceId
      ]
  waitForInstanceRunning env instanceId
  describeHostId env instanceId

stopHost :: AwsEnv -> String -> IO HostStatus
stopHost env instanceId = do
  _ <-
    awsNoJson env
      [ "ec2"
      , "stop-instances"
      , "--instance-ids"
      , instanceId
      ]
  waitForInstanceStopped env instanceId
  describeHostId env instanceId

hostPublicAddress :: AwsEnv -> Host -> IO String
hostPublicAddress env host = do
  status <- describeHost env host
  maybe
    (fail ("Instance has no public address yet: " ++ hostStatusId status))
    pure
    (hostStatusPublicAddress status)

hostInstanceId :: Host -> String
hostInstanceId = hostId0

keyPath :: Key -> FilePath
keyPath = keyPath0

terminateHost :: AwsEnv -> Host -> IO ()
terminateHost env host = terminateHostId env (hostId0 host)

terminateHostId :: AwsEnv -> String -> IO ()
terminateHostId env instanceId = do
  _ <-
    awsNoJson env
      [ "ec2"
      , "terminate-instances"
      , "--instance-ids"
      , instanceId
      ]
  waitForInstanceTerminated env instanceId

ensureAwsCli :: IO FilePath
ensureAwsCli = do
  beforeInstall <- resolveAwsCli
  case beforeInstall of
    Just awsPath -> pure awsPath
    Nothing -> do
      installAwsCli
      afterInstall <- resolveAwsCli
      maybe
        (fail "AWS CLI installation completed, but aws.exe could not be found. Open a new terminal or set AWS_HOST_AWS_CLI to the full aws.exe path.")
        pure
        afterInstall

awsCliVersion :: IO String
awsCliVersion = do
  awsPath <- ensureAwsCli
  (exitCode, stdoutText, stderrText) <- readProcessWithExitCode awsPath ["--version"] ""
  case exitCode of
    ExitSuccess -> pure (firstLine stdoutText)
    ExitFailure code ->
      fail
        (unlines
          [ "aws --version failed with code " ++ show code
          , "path: " ++ awsPath
          , "stdout: " ++ stdoutText
          , "stderr: " ++ stderrText
          ])

applyDiscoveryOverrides :: AwsConfigFile -> IO ()
applyDiscoveryOverrides configFile = do
  setEnv "AWS_REGION" (configRegion configFile)
  setEnv "AWS_DEFAULT_REGION" (configRegion configFile)
  case (configAccessKeyId configFile, configSecretAccessKey configFile) of
    (Just accessKeyId, Just secretAccessKey) -> do
      setEnv "AWS_ACCESS_KEY_ID" accessKeyId
      setEnv "AWS_SECRET_ACCESS_KEY" secretAccessKey
      case configSessionToken configFile of
        Just sessionToken -> setEnv "AWS_SESSION_TOKEN" sessionToken
        Nothing -> pure ()
    (Nothing, Nothing) -> pure ()
    _ -> fail "aws-host.json must specify both accessKeyId and secretAccessKey, or neither."
  case configCredentialsFile configFile of
    Just credentialsFile -> setEnv "AWS_SHARED_CREDENTIALS_FILE" credentialsFile
    Nothing -> pure ()
  case configCredentialsKey configFile of
    Just credentialsKey -> setEnv "AWS_PROFILE" credentialsKey
    Nothing -> pure ()

getDefaultVpcId :: AwsEnv -> IO String
getDefaultVpcId env = do
  DescribeVpcsResponse vpcs <-
    awsJson env
      [ "ec2"
      , "describe-vpcs"
      , "--filters"
      , "Name=is-default,Values=true"
      ]
  maybe (fail "No default VPC found for this account and region.") (\(Vpc vpcId) -> pure vpcId) (listToMaybe vpcs)

findSecurityGroup :: AwsEnv -> String -> String -> IO (Maybe SecurityGroup)
findSecurityGroup env vpcId groupName = do
  DescribeSecurityGroupsResponse securityGroups <-
    awsJson env
      [ "ec2"
      , "describe-security-groups"
      , "--filters"
      , "Name=group-name,Values=" ++ groupName
      , "Name=vpc-id,Values=" ++ vpcId
      ]
  pure (listToMaybe securityGroups)

findKey :: AwsEnv -> String -> IO (Maybe Key)
findKey env keyName = do
  result <-
    awsJsonEither env
      [ "ec2"
      , "describe-key-pairs"
      , "--filters"
      , "Name=key-name,Values=" ++ keyName
      ]
  case result of
    Right (DescribeKeyPairsResponse (_:_)) -> pure (Just (Key keyName ""))
    Right (DescribeKeyPairsResponse []) -> pure Nothing
    Left message
      | "InvalidKeyPair.NotFound" `contains` message -> pure Nothing
      | otherwise -> fail message

instanceTagSpecification :: HostSpec -> String
instanceTagSpecification spec =
  "ResourceType=instance,Tags=[{Key=Name,Value=" ++ hostName0 spec ++ "},{Key=managed-by,Value=aws-host}]"

rootBlockDeviceArgs :: HostSpec -> [String]
rootBlockDeviceArgs spec =
  case hostRootVolumeGb0 spec of
    Nothing -> []
    Just sizeGb ->
      [ "--block-device-mappings"
      , "DeviceName=/dev/xvda,Ebs={VolumeSize=" ++ show sizeGb ++ ",VolumeType=gp3,DeleteOnTermination=true}"
      ]

waitForInstanceRunning :: AwsEnv -> String -> IO ()
waitForInstanceRunning env instanceId =
  waitFor env "instance-running" instanceId

waitForInstanceStopped :: AwsEnv -> String -> IO ()
waitForInstanceStopped env instanceId =
  waitFor env "instance-stopped" instanceId

waitForInstanceTerminated :: AwsEnv -> String -> IO ()
waitForInstanceTerminated env instanceId =
  waitFor env "instance-terminated" instanceId

waitFor :: AwsEnv -> String -> String -> IO ()
waitFor env waiterName instanceId = do
  _ <-
    awsNoJson env
      [ "ec2"
      , "wait"
      , waiterName
      , "--instance-ids"
      , instanceId
      ]
  pure ()

describeInstance :: AwsEnv -> String -> IO Instance
describeInstance env instanceId = do
  DescribeInstancesResponse reservations <-
    awsJson env
      [ "ec2"
      , "describe-instances"
      , "--instance-ids"
      , instanceId
      ]
  maybe
    (fail ("Unable to describe instance: " ++ instanceId))
    pure
    (extractSingleInstance reservations)

extractSingleInstance :: [Reservation] -> Maybe Instance
extractSingleInstance reservations = do
  Reservation instances <- listToMaybe reservations
  listToMaybe instances

hostStatusFromInstance :: Instance -> HostStatus
hostStatusFromInstance instanceDetails =
  HostStatus
    { hostStatusId = instanceId1 instanceDetails
    , hostStatusState = instanceState1 instanceDetails
    , hostStatusPublicAddress = instancePublicDnsName1 instanceDetails <|> instancePublicIpAddress1 instanceDetails
    }

resolveImageId :: AwsEnv -> HostSpec -> IO String
resolveImageId env spec
  | null (hostImage0 spec) = resolveDefaultAmi env
  | otherwise = pure (hostImage0 spec)

hostReference :: String -> Host
hostReference instanceId =
  Host
    { hostId0 = instanceId
    , hostSpecRef = mkHostSpec "" "" "" "" ""
    , hostAddress0 = Nothing
    , hostState0 = "unknown"
    }

keyMaterialPath :: String -> IO FilePath
keyMaterialPath keyName = do
  appDir <- getAppUserDataDirectory "aws-host"
  pure (appDir </> "keys" </> (keyName ++ ".pem"))

keyDirectory :: FilePath -> FilePath
keyDirectory = takeDirectory

defaultAmiParameterName :: String
defaultAmiParameterName = "/aws/service/ami-amazon-linux-latest/al2023-ami-kernel-default-x86_64"

awsJson :: Aeson.FromJSON a => AwsEnv -> [String] -> IO a
awsJson env args = do
  result <- awsJsonEither env args
  either fail pure result

awsJsonEither :: Aeson.FromJSON a => AwsEnv -> [String] -> IO (Either String a)
awsJsonEither env args = do
  result <- awsNoJsonEither env (args ++ ["--output", "json"])
  pure $ do
    output <- result
    case Aeson.eitherDecode (LBS.pack output) of
      Right value -> Right value
      Left message -> Left ("Unable to decode AWS CLI JSON: " ++ message ++ "\nOutput:\n" ++ output)

awsNoJson :: AwsEnv -> [String] -> IO String
awsNoJson env args = do
  result <- awsNoJsonEither env args
  either fail pure result

awsNoJsonEither :: AwsEnv -> [String] -> IO (Either String String)
awsNoJsonEither env args = do
  maybeAwsPath <- resolveAwsCli
  let fullArgs = ["--region", awsRegionName env] ++ args
  case maybeAwsPath of
    Nothing ->
      pure
        (Left
          (unlines
            [ "AWS CLI is not installed or could not be found."
            , "Run: aws-host-cli setup-env"
            , "Or set AWS_HOST_AWS_CLI to the full path of aws.exe."
            ]))
    Just awsPath -> do
      (exitCode, stdoutText, stderrText) <- readProcessWithExitCode awsPath fullArgs ""
      pure
        (case exitCode of
          ExitSuccess -> Right stdoutText
          ExitFailure code ->
            Left
              (unlines
                [ "aws exited with code " ++ show code
                , "path: " ++ awsPath
                , "config: " ++ awsConfigPath env
                , "args: " ++ unwords fullArgs
                , "stdout: " ++ stdoutText
                , "stderr: " ++ stderrText
                ]))

resolveAwsCli :: IO (Maybe FilePath)
resolveAwsCli = do
  maybeOverride <- lookupEnv "AWS_HOST_AWS_CLI"
  case maybeOverride of
    Just override -> do
      exists <- doesFileExist override
      if exists
        then pure (Just override)
        else fail ("AWS_HOST_AWS_CLI is set but does not exist: " ++ override)
    Nothing -> do
      maybePath <- findExecutable "aws"
      case maybePath of
        Just awsPath -> pure (Just awsPath)
        Nothing -> findFirstExisting standardAwsCliPaths

standardAwsCliPaths :: [FilePath]
standardAwsCliPaths =
  [ "C:\\Program Files\\Amazon\\AWSCLIV2\\aws.exe"
  , "C:\\Program Files (x86)\\Amazon\\AWSCLIV2\\aws.exe"
  ]

findFirstExisting :: [FilePath] -> IO (Maybe FilePath)
findFirstExisting [] = pure Nothing
findFirstExisting (path:rest) = do
  exists <- doesFileExist path
  if exists
    then pure (Just path)
    else findFirstExisting rest

installAwsCli :: IO ()
installAwsCli = do
  wingetResult <- installAwsCliWithWinget
  case wingetResult of
    Right _ -> pure ()
    Left wingetMessage -> do
      msiResult <- installAwsCliWithMsi
      case msiResult of
        Right _ -> pure ()
        Left msiMessage ->
          fail
            (unlines
              [ "Unable to install AWS CLI."
              , ""
              , "winget result:"
              , wingetMessage
              , ""
              , "official MSI result:"
              , msiMessage
              ])

installAwsCliWithWinget :: IO (Either String ())
installAwsCliWithWinget = do
  maybeWinget <- findExecutable "winget"
  case maybeWinget of
    Nothing -> pure (Left "winget.exe was not found.")
    Just wingetPath -> do
      (exitCode, stdoutText, stderrText) <-
        readProcessWithExitCode
          wingetPath
          [ "install"
          , "--id"
          , "Amazon.AWSCLI"
          , "--source"
          , "winget"
          , "--accept-package-agreements"
          , "--accept-source-agreements"
          , "--disable-interactivity"
          ]
          ""
      pure (exitCodeToEither exitCode stdoutText stderrText)

installAwsCliWithMsi :: IO (Either String ())
installAwsCliWithMsi = do
  tempDir <- getTemporaryDirectory
  let msiPath = tempDir </> "AWSCLIV2.msi"
      downloadCommand =
        "$ProgressPreference='SilentlyContinue'; Invoke-WebRequest -Uri 'https://awscli.amazonaws.com/AWSCLIV2.msi' -OutFile "
          ++ quotePowerShell msiPath
  downloadResult <-
    readProcessWithExitCode
      "powershell"
      [ "-NoProfile"
      , "-ExecutionPolicy"
      , "Bypass"
      , "-Command"
      , downloadCommand
      ]
      ""
  case uncurry3 exitCodeToEither downloadResult of
    Left message -> pure (Left ("download failed:\n" ++ message))
    Right _ -> do
      installResult <-
        readProcessWithExitCode
          "msiexec.exe"
          [ "/i"
          , msiPath
          , "/qn"
          , "/norestart"
          ]
          ""
      pure (uncurry3 exitCodeToEither installResult)

exitCodeToEither :: ExitCode -> String -> String -> Either String ()
exitCodeToEither exitCode stdoutText stderrText =
  case exitCode of
    ExitSuccess -> Right ()
    ExitFailure code ->
      Left
        (unlines
          [ "exit code: " ++ show code
          , "stdout: " ++ stdoutText
          , "stderr: " ++ stderrText
          ])

uncurry3 :: (a -> b -> c -> d) -> (a, b, c) -> d
uncurry3 f (a, b, c) = f a b c

quotePowerShell :: String -> String
quotePowerShell value = "'" ++ concatMap escape value ++ "'"
  where
    escape '\'' = "''"
    escape char = [char]

firstLine :: String -> String
firstLine value =
  case lines value of
    [] -> value
    line:_ -> line

isDuplicateSecurityGroupError :: String -> Bool
isDuplicateSecurityGroupError message = "InvalidGroup.Duplicate" `contains` message

isDuplicatePermissionError :: String -> Bool
isDuplicatePermissionError message = "InvalidPermission.Duplicate" `contains` message

contains :: String -> String -> Bool
contains needle haystack = any (needle `prefixOf`) (tails haystack)

prefixOf :: String -> String -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (left:restLeft) (right:restRight) = left == right && prefixOf restLeft restRight

tails :: [a] -> [[a]]
tails [] = [[]]
tails xs@(_:rest) = xs : tails rest
