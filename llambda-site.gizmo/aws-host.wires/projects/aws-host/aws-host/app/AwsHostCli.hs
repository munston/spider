{-# LANGUAGE OverloadedStrings #-}
module Main where

import AwsSimpleInstanceManager
import Control.Exception
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import SshAccessInterface
import Transport
import Transport.TCP
import qualified Transport.TCP as TCP
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd

type Key = AwsSimpleInstanceManager.Key

data ManagedHostState =
  ManagedHostState
    { managedInstanceId :: String
    , managedHostAddress :: String
    , managedRegion :: String
    , managedKeyName :: String
    , managedSecurityGroupName :: String
    }
  deriving (Eq, Show)

instance Aeson.FromJSON ManagedHostState where
  parseJSON =
    Aeson.withObject "ManagedHostState" $ \obj ->
      ManagedHostState
        <$> obj Aeson..: "instanceId"
        <*> obj Aeson..: "hostAddress"
        <*> obj Aeson..: "region"
        <*> obj Aeson..: "keyName"
        <*> obj Aeson..: "securityGroupName"

instance Aeson.ToJSON ManagedHostState where
  toJSON state =
    Aeson.object
      [ "instanceId" Aeson..= managedInstanceId state
      , "hostAddress" Aeson..= managedHostAddress state
      , "region" Aeson..= managedRegion state
      , "keyName" Aeson..= managedKeyName state
      , "securityGroupName" Aeson..= managedSecurityGroupName state
      ]

data NodeRegistry =
  NodeRegistry
    { registryNodes :: [NodeRecord]
    }
  deriving (Eq, Show)

data NodeRecord =
  NodeRecord
    { nodeName :: String
    , nodeInstanceId :: String
    , nodeHostAddress :: String
    , nodeRegion :: String
    , nodeSshUser :: String
    , nodeKeyName :: String
    , nodeDaemonPort :: Int
    , nodeTrustedPeers :: [String]
    }
  deriving (Eq, Show)

instance Aeson.FromJSON NodeRegistry where
  parseJSON =
    Aeson.withObject "NodeRegistry" $ \obj ->
      NodeRegistry <$> obj Aeson..: "nodes"

instance Aeson.ToJSON NodeRegistry where
  toJSON registry =
    Aeson.object ["nodes" Aeson..= registryNodes registry]

instance Aeson.FromJSON NodeRecord where
  parseJSON =
    Aeson.withObject "NodeRecord" $ \obj ->
      NodeRecord
        <$> obj Aeson..: "name"
        <*> obj Aeson..: "instanceId"
        <*> obj Aeson..: "hostAddress"
        <*> obj Aeson..: "region"
        <*> obj Aeson..: "sshUser"
        <*> obj Aeson..: "keyName"
        <*> obj Aeson..: "daemonPort"
        <*> obj Aeson..: "trustedPeers"

instance Aeson.ToJSON NodeRecord where
  toJSON node =
    Aeson.object
      [ "name" Aeson..= nodeName node
      , "instanceId" Aeson..= nodeInstanceId node
      , "hostAddress" Aeson..= nodeHostAddress node
      , "region" Aeson..= nodeRegion node
      , "sshUser" Aeson..= nodeSshUser node
      , "keyName" Aeson..= nodeKeyName node
      , "daemonPort" Aeson..= nodeDaemonPort node
      , "trustedPeers" Aeson..= nodeTrustedPeers node
      ]

data ServerRegistry =
  ServerRegistry
    { registryServers :: [ServerRecord]
    }
  deriving (Eq, Show)

data ServerRecord =
  ServerRecord
    { serverName :: String
    , serverNodeName :: String
    , serverPort :: Int
    , serverCommand :: String
    }
  deriving (Eq, Show)

instance Aeson.FromJSON ServerRegistry where
  parseJSON =
    Aeson.withObject "ServerRegistry" $ \obj ->
      ServerRegistry <$> obj Aeson..: "servers"

instance Aeson.ToJSON ServerRegistry where
  toJSON registry =
    Aeson.object ["servers" Aeson..= registryServers registry]

instance Aeson.FromJSON ServerRecord where
  parseJSON =
    Aeson.withObject "ServerRecord" $ \obj ->
      ServerRecord
        <$> obj Aeson..: "name"
        <*> obj Aeson..: "node"
        <*> obj Aeson..: "port"
        <*> obj Aeson..: "command"

instance Aeson.ToJSON ServerRecord where
  toJSON server =
    Aeson.object
      [ "name" Aeson..= serverName server
      , "node" Aeson..= serverNodeName server
      , "port" Aeson..= serverPort server
      , "command" Aeson..= serverCommand server
      ]

main :: IO ()
main = do
  args <- getArgs
  dispatchArgs (expandButtonArgs args)

expandButtonArgs :: [String] -> [String]
expandButtonArgs args =
  case args of
    [packed] -> words packed
    _ -> args

dispatchArgs :: [String] -> IO ()
dispatchArgs args =
  case args of
    ["setup-env"] -> runSetupEnv
    ["check-env"] -> runCheckEnv
    ["current-host"] -> runCurrentHost
    ["nodes"] -> runNodes
    ["node-add-current", name] -> runNodeAddCurrent name
    ["node-add", name, instanceId, hostAddress] -> runNodeAdd name instanceId hostAddress
    ["node-remove", name] -> runNodeRemove name
    ["node-ping", name] -> runNodePing name
    ["node-ssh-check", name] -> runNodeSshCheck name
    ["setup-node-haskell", name] -> runSetupNodeHaskell name
    ["deploy-source-node", name] -> runDeploySourceNode name
    ["refresh-source-node", name] -> runRefreshSourceNode name
    ["deploy-buttons-node", name] -> runDeployButtonsNode name
    ["deploy-controller-node", name] -> runDeployControllerNode name
    ["stop-node-daemon", name] -> runStopNodeDaemon name
    ["trust-node", fromName, toName] -> runTrustNode fromName toName
    ["sync-network-config"] -> runSyncNetworkConfig
    ["servers"] -> runServers
    ["server-add", name, nodeName0, portText, command] -> runServerAdd name nodeName0 portText command
    ["server-ping", name] -> runServerPing name
    ["remote-buttons", nodeName0, target] -> runRemoteButtons nodeName0 target
    ["remote-buttons-clean", nodeName0, target] -> runRemoteButtonsClean nodeName0 target
    ("remote-buttons-env":nodeName0:target:assignments) -> runRemoteButtonsEnv nodeName0 target assignments
    ["create-named", name] -> runCreateNamed name
    ["terminate-node", name] -> runTerminateNode name
    ["create"] -> runCreate
    ["status"] -> runStatus =<< loadCurrentInstanceId
    ["status", instanceId] -> runStatus instanceId
    ["ssh-check"] -> runSshCheck =<< loadCurrentInstanceId
    ["ssh-check", instanceId] -> runSshCheck instanceId
    ["setup-remote-haskell"] -> runSetupRemoteHaskell =<< loadCurrentInstanceId
    ["setup-remote-haskell", instanceId] -> runSetupRemoteHaskell instanceId
    ["open-daemon-port"] -> runOpenDaemonPort
    ["deploy-source"] -> runDeploySource =<< loadCurrentInstanceId
    ["deploy-source", instanceId] -> runDeploySource instanceId
    ["deploy-nix"] -> runDeployNix =<< loadCurrentInstanceId
    ["deploy-nix", instanceId] -> runDeployNix instanceId
    ["verify-daemon", hostOrNode] -> runVerifyDaemon hostOrNode
    ["start", instanceId] -> runStart instanceId
    ["stop", instanceId] -> runStop instanceId
    ["terminate", instanceId] -> runTerminate instanceId
    _ -> RW.putStrLn usageText

runSetupEnv :: IO ()
runSetupEnv = do
  awsPath <- ensureAwsCli
  versionText <- awsCliVersion
  RW.putStrLn ("AWS CLI path: " ++ awsPath)
  RW.putStrLn ("AWS CLI version: " ++ versionText)

runCheckEnv :: IO ()
runCheckEnv = do
  awsPath <- ensureAwsCli
  versionText <- awsCliVersion
  env <- loadConfiguredEnv
  imageId <- resolveDefaultAmi env
  RW.putStrLn ("AWS CLI path: " ++ awsPath)
  RW.putStrLn ("AWS CLI version: " ++ versionText)
  RW.putStrLn ("default AMI: " ++ imageId)

runCurrentHost :: IO ()
runCurrentHost = do
  maybeState <- loadManagedHostState
  case maybeState of
    Nothing -> RW.putStrLn "No current host recorded."
    Just state -> do
      RW.putStrLn ("state file: " ++ managedHostStatePathLiteral)
      RW.putStrLn ("instance id: " ++ managedInstanceId state)
      RW.putStrLn ("host address: " ++ managedHostAddress state)
      RW.putStrLn ("region: " ++ managedRegion state)
      RW.putStrLn ("key name: " ++ managedKeyName state)
      RW.putStrLn ("security group: " ++ managedSecurityGroupName state)

runNodes :: IO ()
runNodes = do
  registry <- loadNodeRegistry
  RW.putStrLn ("nodes file: " ++ nodesRegistryPathLiteral)
  case registryNodes registry of
    [] -> RW.putStrLn "No nodes registered."
    nodes0 -> mapM_ printNode nodes0

runNodeAddCurrent :: String -> IO ()
runNodeAddCurrent name = do
  state <- requireManagedHostState
  port <- loadDaemonPort
  sshUser <- maybe "ec2-user" id <$> lookupEnv "AWS_HOST_SSH_USER"
  let node =
        NodeRecord
          { nodeName = name
          , nodeInstanceId = managedInstanceId state
          , nodeHostAddress = managedHostAddress state
          , nodeRegion = managedRegion state
          , nodeSshUser = sshUser
          , nodeKeyName = managedKeyName state
          , nodeDaemonPort = port
          , nodeTrustedPeers = []
          }
  upsertNode node
  RW.putStrLn ("registered current host as node: " ++ name)

runNodeAdd :: String -> String -> String -> IO ()
runNodeAdd name instanceId hostAddress = do
  port <- loadDaemonPort
  keyName0 <- maybe "aws-host-proof-key" id <$> lookupEnv "AWS_HOST_KEY_NAME"
  sshUser <- maybe "ec2-user" id <$> lookupEnv "AWS_HOST_SSH_USER"
  let node =
        NodeRecord
          { nodeName = name
          , nodeInstanceId = instanceId
          , nodeHostAddress = hostAddress
          , nodeRegion = "from-config"
          , nodeSshUser = sshUser
          , nodeKeyName = keyName0
          , nodeDaemonPort = port
          , nodeTrustedPeers = []
          }
  upsertNode node
  RW.putStrLn ("registered node: " ++ name)

runNodeRemove :: String -> IO ()
runNodeRemove name = do
  registry <- loadNodeRegistry
  saveNodeRegistry
    registry
      { registryNodes =
          map (removeTrustedPeer name) (filter (\node -> nodeName node /= name) (registryNodes registry))
      }
  RW.putStrLn ("removed node: " ++ name)

runNodePing :: String -> IO ()
runNodePing name = do
  node <- requireNode name
  runVerifyHost (nodeHostAddress node) (nodeDaemonPort node)

runNodeSshCheck :: String -> IO ()
runNodeSshCheck name = do
  node <- requireNode name
  session <- loadNodeSshSession node
  result <- runRemoteCommand session "whoami && uname -a"
  RW.putStr result

runSetupNodeHaskell :: String -> IO ()
runSetupNodeHaskell name = do
  node <- requireNode name
  session <- loadNodeSshSession node
  runSetupRemoteHaskellSession session

runDeploySourceNode :: String -> IO ()
runDeploySourceNode name = do
  node <- requireNode name
  session <- loadNodeSshSession node
  runDeploySourceSession session

runRefreshSourceNode :: String -> IO ()
runRefreshSourceNode name = do
  node <- requireNode name
  session <- loadNodeSshSession node
  runRefreshSourceSession session

runDeployButtonsNode :: String -> IO ()
runDeployButtonsNode name = do
  node <- requireNode name
  session <- loadNodeSshSession node
  runDeployButtonsSession session

runDeployControllerNode :: String -> IO ()
runDeployControllerNode name = do
  node <- requireNode name
  session <- loadNodeSshSession node
  runDeployControllerSession session

runStopNodeDaemon :: String -> IO ()
runStopNodeDaemon name = do
  node <- requireNode name
  session <- loadNodeSshSession node
  output <- stopRemoteDaemon session
  RW.putStr output

runTrustNode :: String -> String -> IO ()
runTrustNode fromName toName = do
  registry <- loadNodeRegistry
  _ <- requireNodeFrom registry fromName
  _ <- requireNodeFrom registry toName
  let updated =
        registry
          { registryNodes =
              map
                (\node ->
                  if nodeName node == fromName
                    then node { nodeTrustedPeers = addUnique toName (nodeTrustedPeers node) }
                    else node)
                (registryNodes registry)
          }
  saveNodeRegistry updated
  RW.putStrLn (fromName ++ " now trusts " ++ toName)

runSyncNetworkConfig :: IO ()
runSyncNetworkConfig = do
  registry <- loadNodeRegistry
  case registryNodes registry of
    [] -> RW.putStrLn "No nodes registered."
    nodes0 -> mapM_ (syncNodeNetworkConfig registry) nodes0

runServers :: IO ()
runServers = do
  registry <- loadServerRegistry
  RW.putStrLn ("servers file: " ++ serversRegistryPathLiteral)
  case registryServers registry of
    [] -> RW.putStrLn "No servers registered."
    servers0 -> mapM_ printServer servers0

runServerAdd :: String -> String -> String -> String -> IO ()
runServerAdd name nodeName0 portText command = do
  _ <- requireNode nodeName0
  port <- parsePortText "server port" portText
  let server =
        ServerRecord
          { serverName = name
          , serverNodeName = nodeName0
          , serverPort = port
          , serverCommand = command
          }
  upsertServer server
  RW.putStrLn ("registered server: " ++ name)

runServerPing :: String -> IO ()
runServerPing name = do
  server <- requireServer name
  node <- requireNode (serverNodeName server)
  runVerifyHost (nodeHostAddress node) (serverPort server)

runCreate :: IO ()
runCreate = do
  hostName <- maybe "aws-host-proof" id <$> lookupEnv "AWS_HOST_NAME"
  runCreateWithName hostName

runCreateNamed :: String -> IO ()
runCreateNamed name = do
  runCreateWithName name
  runNodeAddCurrent name

runCreateWithName :: String -> IO ()
runCreateWithName hostName = do
  env <- loadConfiguredEnv
  maybeImageId <- lookupEnv "AWS_HOST_AMI"
  imageId <- maybe (resolveDefaultAmi env) pure maybeImageId
  instanceType <- maybe "t3.nano" id <$> lookupEnv "AWS_HOST_INSTANCE_TYPE"
  securityGroupName <- maybe "aws-host-proof-sg" id <$> lookupEnv "AWS_HOST_SECURITY_GROUP"
  keyName <- maybe "aws-host-proof-key" id <$> lookupEnv "AWS_HOST_KEY_NAME"
  rootVolumeGb <- loadRootVolumeGb
  securityGroup <- ensureSecurityGroup env securityGroupName
  _ <- allowTcp env securityGroup (tcpPort 22)
  _ <- ensureKey env keyName
  host <- createHost env (mkHostSpecWithRootVolume hostName imageId instanceType securityGroupName keyName (Just rootVolumeGb))
  address <- hostPublicAddress env host
  saveManagedHostState
    ManagedHostState
      { managedInstanceId = hostInstanceId host
      , managedHostAddress = address
      , managedRegion = "from-config"
      , managedKeyName = keyName
      , managedSecurityGroupName = securityGroupName
      }
  RW.putStrLn ("instance id: " ++ hostInstanceId host)
  RW.putStrLn ("host address: " ++ address)
  RW.putStrLn ("launch AMI: " ++ imageId)

runStatus :: String -> IO ()
runStatus instanceId = do
  env <- loadConfiguredEnv
  status <- describeHostId env instanceId
  RW.putStrLn (show status)

runSshCheck :: String -> IO ()
runSshCheck instanceId = do
  session <- loadSshSession instanceId
  result <- runRemoteCommand session "whoami && uname -a"
  RW.putStr result

runSetupRemoteHaskell :: String -> IO ()
runSetupRemoteHaskell instanceId = do
  session <- loadSshSession instanceId
  runSetupRemoteHaskellSession session

runSetupRemoteHaskellSession :: SshSession -> IO ()
runSetupRemoteHaskellSession session = do
  result <- runRemoteCommand session (remoteGhcupBootstrapCommand ++ "; " ++ remoteHaskellVersionCommand)
  RW.putStr result

runOpenDaemonPort :: IO ()
runOpenDaemonPort = do
  env <- loadConfiguredEnv
  port <- loadDaemonPort
  securityGroupName <- maybe "aws-host-proof-sg" id <$> lookupEnv "AWS_HOST_SECURITY_GROUP"
  securityGroup <- ensureSecurityGroup env securityGroupName
  _ <- allowTcp env securityGroup (tcpPort port)
  RW.putStrLn ("opened daemon port: " ++ show port)

runDeploySource :: String -> IO ()
runDeploySource instanceId = do
  runOpenDaemonPort
  session <- loadSshSession instanceId
  runDeploySourceSession session

runDeploySourceSession :: SshSession -> IO ()
runDeploySourceSession session = do
  port <- loadDaemonPort
  projectRoot <- findProjectRoot
  let remoteRoot = remoteHome session ++ "/aws-host-deploy"
      remoteLayer = remoteRoot ++ "/aws-host"                         -- wrapper folder to hold both projects
      remoteSource = remoteLayer ++ "/" ++ takeFileName projectRoot  -- will be .../aws-host/aws-host
      remoteBin = remoteRoot ++ "/bin"
      remoteLog = remoteLayer ++ "/daemon.log"
  -- Copy this project only if it is not already present; refresh is a separate explicit cleanup concern.
  copyDirectoryIfMissing session projectRoot remoteLayer
  -- list the wrapper folder on the remote to confirm the project was copied
  listing <- runRemoteCommand session ("ls -la " ++ remoteLayer ++ " || true")
  RW.putStrLn ("remote deploy layer listing:\n" ++ listing)
  _ <- runRemoteCommand session remoteGhcupBootstrapCommand
  _ <-
    runRemoteCommand
      session
      ("export PATH=$HOME/.ghcup/bin:$PATH; cd "
        ++ remoteSource
        ++ " && mkdir -p "
        ++ remoteBin
        ++ " && cabal v2-install exe:daemon-transport-verification --install-method=copy --installdir="
        ++ remoteBin
        ++ " --overwrite-policy=always")
  _ <- startRemoteDaemon session port remoteBin remoteLog
  RW.putStrLn ("deployed source build to " ++ remoteBin)
  RW.putStrLn ("daemon log: " ++ remoteLog)

runRefreshSourceSession :: SshSession -> IO ()
runRefreshSourceSession session = do
  projectRoot <- findProjectRoot
  let remoteRoot = remoteHome session ++ "/aws-host-deploy"
      remoteLayer = remoteRoot ++ "/aws-host"
      remoteSource = remoteLayer ++ "/" ++ takeFileName projectRoot
  _ <- runRemoteCommand session ("rm -rf " ++ shellQuote remoteSource ++ " && mkdir -p " ++ shellQuote remoteLayer)
  RW.putStrLn ("remote source refresh uploading: " ++ projectRoot ++ " -> " ++ remoteLayer)
  copySourceDirectory session projectRoot remoteLayer

runDeployButtonsSession :: SshSession -> IO ()
runDeployButtonsSession session = do
  buttonsRoot <- findButtonsRoot
  let remoteRoot = remoteHome session ++ "/aws-host-deploy"
      remoteButtonsSource = remoteRoot ++ "/buttons-src"
      remoteButtonsProject = remoteButtonsSource ++ "/" ++ takeFileName buttonsRoot
      remoteButtonsBin = remoteRoot ++ "/buttons/bin"
  copyDirectoryIfMissing session buttonsRoot remoteButtonsSource
  listing <- runRemoteCommand session ("ls -la " ++ remoteButtonsSource ++ " || true")
  RW.putStrLn ("remote buttons source listing:\n" ++ listing)
  _ <- runRemoteCommand session remoteGhcupBootstrapCommand
  output <-
    runRemoteCommand
      session
      ("export PATH=$HOME/.ghcup/bin:$PATH; cd "
        ++ remoteButtonsProject
        ++ " && mkdir -p "
        ++ remoteButtonsBin
        ++ " && cabal v2-install exe:buttons --install-method=copy --installdir="
        ++ remoteButtonsBin
        ++ " --overwrite-policy=always")
  RW.putStr output
  RW.putStrLn ("deployed remote buttons to " ++ remoteButtonsBin)

runDeployControllerSession :: SshSession -> IO ()
runDeployControllerSession session = do
  projectRoot <- findProjectRoot
  let remoteRoot = remoteHome session ++ "/aws-host-deploy"
      remoteLayer = remoteRoot ++ "/aws-host"
      remoteSource = remoteLayer ++ "/" ++ takeFileName projectRoot
      remoteBin = remoteRoot ++ "/bin"
  copyDirectoryIfMissing session projectRoot remoteLayer
  _ <- runRemoteCommand session remoteGhcupBootstrapCommand
  output <-
    runRemoteCommand
      session
      ("export PATH=$HOME/.ghcup/bin:$PATH; cd "
        ++ remoteSource
        ++ " && mkdir -p "
        ++ remoteBin
        ++ " && cabal v2-install exe:aws-host-cli --install-method=copy --installdir="
        ++ remoteBin
        ++ " --overwrite-policy=always")
  RW.putStr output
  RW.putStrLn ("deployed remote controller to " ++ remoteBin)

copyDirectoryIfMissing :: SshSession -> FilePath -> FilePath -> IO ()
copyDirectoryIfMissing session localPath remoteParent = do
  let remoteTarget = remoteParent ++ "/" ++ takeFileName localPath
  existsText <-
    runRemoteCommand
      session
      ("if [ -d "
        ++ shellQuote remoteTarget
        ++ " ]; then echo present; else echo missing; fi")
  case lines existsText of
    "present":_ ->
      RW.putStrLn ("remote copy skipped, already present: " ++ remoteTarget)
    _ -> do
      _ <- runRemoteCommand session ("mkdir -p " ++ shellQuote remoteParent)
      RW.putStrLn ("remote copy uploading: " ++ localPath ++ " -> " ++ remoteParent)
      copySourceDirectory session localPath remoteParent

copySourceDirectory :: SshSession -> FilePath -> FilePath -> IO ()
copySourceDirectory session localPath remoteParent = do
  let remoteTarget = remoteParent ++ "/" ++ takeFileName localPath
  _ <- runRemoteCommand session ("mkdir -p " ++ shellQuote remoteTarget)
  entries <- filter shouldCopySourceEntry <$> listDirectory localPath
  mapM_ (\entry -> copyFiles session (localPath </> entry) remoteTarget) entries

shouldCopySourceEntry :: FilePath -> Bool
shouldCopySourceEntry entry =
  entry `notElem` excluded
    && not (hasSuffix ".skip" entry)
  where
    excluded =
      [ ".git"
      , "bin"
      , "dist-newstyle"
      ]

hasSuffix :: Eq a => [a] -> [a] -> Bool
hasSuffix suffix value =
  suffix == drop (length value - length suffix) value

findProjectRoot :: IO FilePath
findProjectRoot = do
  maybeProjectRoot <- lookupEnv "AWS_HOST_PROJECT_ROOT"
  case maybeProjectRoot of
    Just projectRoot -> pure projectRoot
    Nothing -> do
      cwd <- getCurrentDirectory
      cwdHasProject <- doesFileExist (cwd </> "cabal.project")
      if cwdHasProject
        then pure cwd
        else do
          exePath <- getExecutablePath
          let candidate = takeDirectory (takeDirectory exePath)
          candidateHasProject <- doesFileExist (candidate </> "cabal.project")
          if candidateHasProject
            then pure candidate
            else pure cwd

findButtonsRoot :: IO FilePath
findButtonsRoot = do
  maybeRoot <- lookupEnv "BUTTONS_PROJECT_ROOT"
  case maybeRoot of
    Just root -> pure root
    Nothing -> do
      projectRoot <- findProjectRoot
      pure (takeDirectory projectRoot </> "buttons")

runRemoteButtons :: String -> FilePath -> IO ()
runRemoteButtons nodeName0 target = runRemoteButtonsWith False [] nodeName0 target

runRemoteButtonsClean :: String -> FilePath -> IO ()
runRemoteButtonsClean nodeName0 target = runRemoteButtonsWith True [] nodeName0 target

runRemoteButtonsEnv :: String -> FilePath -> [String] -> IO ()
runRemoteButtonsEnv nodeName0 target assignments = do
  environment <- traverse parseEnvAssignment assignments
  runRemoteButtonsWith False environment nodeName0 target

runRemoteButtonsWith :: Bool -> [(String, String)] -> String -> FilePath -> IO ()
runRemoteButtonsWith clean environment nodeName0 target = do
  node <- requireNode nodeName0
  session <- loadNodeSshSession node
  output <-
    runRemoteCommand
      session
      ("set -e; "
        ++ "buttons_exe=$HOME/aws-host-deploy/buttons/bin/buttons; "
        ++ "if [ ! -x \"$buttons_exe\" ]; then buttons_exe=$HOME/.local/bin/buttons; fi; "
        ++ "if [ ! -x \"$buttons_exe\" ]; then buttons_exe=$(command -v buttons || true); fi; "
        ++ "if [ -z \"$buttons_exe\" ] || [ ! -x \"$buttons_exe\" ]; then echo 'buttons executable not found on remote'; exit 1; fi; "
        ++ environmentPrefix environment
        ++ "\"$buttons_exe\""
        ++ (if clean then " --clean " else " ")
        ++ " "
        ++ shellQuote target)
  RW.putStr output

environmentPrefix :: [(String, String)] -> String
environmentPrefix [] = ""
environmentPrefix assignments =
  "env " ++ unwords (map render assignments) ++ " "
  where
    render (name, value) = shellQuote (name ++ "=" ++ value)

parseEnvAssignment :: String -> IO (String, String)
parseEnvAssignment raw =
  case break (== '=') raw of
    (name, '=':value) | validEnvName name -> pure (name, value)
    _ -> fail ("Environment assignment must be NAME=value with a Cmd.shell-safe NAME: " ++ raw)

validEnvName :: String -> Bool
validEnvName [] = False
validEnvName (first:rest) =
  validFirst first && all validRest rest
  where
    validFirst char = char == '_' || (char >= 'A' && char <= 'Z') || (char >= 'a' && char <= 'z')
    validRest char = validFirst char || (char >= '0' && char <= '9')

runDeployNix :: String -> IO ()
runDeployNix instanceId = do
  runOpenDaemonPort
  session <- loadSshSession instanceId
  port <- loadDaemonPort
  _ <- runRemoteCommand session remoteNixBootstrapCommand
  storePath <- buildNixClosureWithWsl
  copyNixClosureWithWsl session storePath
  _ <- startRemoteDaemon session port (storePath ++ "/bin") (remoteHome session ++ "/aws-host-deploy/daemon.log")
  RW.putStrLn ("deployed Nix closure: " ++ storePath)

runVerifyDaemon :: String -> IO ()
runVerifyDaemon hostOrNode = do
  port <- loadDaemonPort
  maybeNode <- findNode hostOrNode
  let (host, selectedPort) =
        case maybeNode of
          Just node -> (nodeHostAddress node, nodeDaemonPort node)
          Nothing -> (hostOrNode, port)
  runVerifyHost host selectedPort

runVerifyHost :: String -> Int -> IO ()
runVerifyHost host port = do
  response <-
    bracket
      (start (TCP.TcpClient host port) :: IO TcpH)
      stop
      (\client -> do
        send client "ping"
        receive client)
  case response of
    Just "pong" -> RW.putStrLn "daemon verified: pong"
    Just other -> fail ("daemon returned unexpected response: " ++ other)
    Nothing -> fail "daemon closed before responding"

runStart :: String -> IO ()
runStart instanceId = do
  env <- loadConfiguredEnv
  status <- startHost env instanceId
  RW.putStrLn (show status)

runStop :: String -> IO ()
runStop instanceId = do
  env <- loadConfiguredEnv
  status <- stopHost env instanceId
  RW.putStrLn (show status)

runTerminate :: String -> IO ()
runTerminate instanceId = do
  env <- loadConfiguredEnv
  terminateHostId env instanceId
  RW.putStrLn ("terminated instance: " ++ instanceId)

runTerminateNode :: String -> IO ()
runTerminateNode name = do
  node <- requireNode name
  runTerminate (nodeInstanceId node)
  runNodeRemove name

loadConfiguredEnv :: IO AwsEnv
loadConfiguredEnv = do
  maybeConfigPath <- lookupEnv "AWS_HOST_CONFIG"
  configPath <- resolveConfigPath maybeConfigPath
  loadAwsEnv configPath

loadCurrentInstanceId :: IO String
loadCurrentInstanceId = do
  maybeState <- loadManagedHostState
  case maybeState of
    Just state -> pure (managedInstanceId state)
    Nothing ->
      fail
        ("No current host recorded. Run aws-host-cli create first, or pass an instance id explicitly. State path: "
          ++ managedHostStatePathLiteral)

requireManagedHostState :: IO ManagedHostState
requireManagedHostState = do
  maybeState <- loadManagedHostState
  case maybeState of
    Just state -> pure state
    Nothing -> fail ("No current host recorded. State path: " ++ managedHostStatePathLiteral)

loadManagedHostState :: IO (Maybe ManagedHostState)
loadManagedHostState = do
  path <- managedHostStatePath
  exists <- doesFileExist path
  if exists
    then do
      decoded <- Aeson.eitherDecodeFileStrict' path
      case decoded of
        Right state -> pure (Just state)
        Left message -> fail ("Unable to read managed host state at " ++ path ++ ": " ++ message)
    else pure Nothing

saveManagedHostState :: ManagedHostState -> IO ()
saveManagedHostState state = do
  path <- managedHostStatePath
  createDirectoryIfMissing True (takeDirectory path)
  RW.writeFileLazyBytes path (Aeson.encode state)
  RW.putStrLn ("saved current host: " ++ path)

managedHostStatePath :: IO FilePath
managedHostStatePath = do
  appDir <- getAppUserDataDirectory "aws-host"
  pure (appDir </> "current-host.json")

managedHostStatePathLiteral :: FilePath
managedHostStatePathLiteral = "%APPDATA%\\aws-host\\current-host.json"

loadNodeRegistry :: IO NodeRegistry
loadNodeRegistry = do
  path <- nodesRegistryPath
  exists <- doesFileExist path
  if exists
    then either (fail . ("Unable to read node registry: " ++)) pure =<< Aeson.eitherDecodeFileStrict' path
    else pure (NodeRegistry [])

saveNodeRegistry :: NodeRegistry -> IO ()
saveNodeRegistry registry = do
  path <- nodesRegistryPath
  createDirectoryIfMissing True (takeDirectory path)
  RW.writeFileLazyBytes path (Aeson.encode registry)

nodesRegistryPath :: IO FilePath
nodesRegistryPath = do
  appDir <- getAppUserDataDirectory "aws-host"
  pure (appDir </> "nodes.json")

nodesRegistryPathLiteral :: FilePath
nodesRegistryPathLiteral = "%APPDATA%\\aws-host\\nodes.json"

loadServerRegistry :: IO ServerRegistry
loadServerRegistry = do
  path <- serversRegistryPath
  exists <- doesFileExist path
  if exists
    then either (fail . ("Unable to read server registry: " ++)) pure =<< Aeson.eitherDecodeFileStrict' path
    else pure (ServerRegistry [])

saveServerRegistry :: ServerRegistry -> IO ()
saveServerRegistry registry = do
  path <- serversRegistryPath
  createDirectoryIfMissing True (takeDirectory path)
  RW.writeFileLazyBytes path (Aeson.encode registry)

serversRegistryPath :: IO FilePath
serversRegistryPath = do
  appDir <- getAppUserDataDirectory "aws-host"
  pure (appDir </> "servers.json")

serversRegistryPathLiteral :: FilePath
serversRegistryPathLiteral = "%APPDATA%\\aws-host\\servers.json"

upsertNode :: NodeRecord -> IO ()
upsertNode node = do
  registry <- loadNodeRegistry
  saveNodeRegistry registry { registryNodes = node : filter ((/= nodeName node) . nodeName) (registryNodes registry) }

upsertServer :: ServerRecord -> IO ()
upsertServer server = do
  registry <- loadServerRegistry
  saveServerRegistry registry { registryServers = server : filter ((/= serverName server) . serverName) (registryServers registry) }

findNode :: String -> IO (Maybe NodeRecord)
findNode name = do
  registry <- loadNodeRegistry
  pure (findByName nodeName name (registryNodes registry))

requireNode :: String -> IO NodeRecord
requireNode name = do
  registry <- loadNodeRegistry
  requireNodeFrom registry name

requireNodeFrom :: NodeRegistry -> String -> IO NodeRecord
requireNodeFrom registry name =
  case findByName nodeName name (registryNodes registry) of
    Just node -> pure node
    Nothing -> fail ("Unknown node: " ++ name)

requireServer :: String -> IO ServerRecord
requireServer name = do
  registry <- loadServerRegistry
  case findByName serverName name (registryServers registry) of
    Just server -> pure server
    Nothing -> fail ("Unknown server: " ++ name)

findByName :: (a -> String) -> String -> [a] -> Maybe a
findByName _ _ [] = Nothing
findByName nameOf wanted (item:rest)
  | nameOf item == wanted = Just item
  | otherwise = findByName nameOf wanted rest

removeTrustedPeer :: String -> NodeRecord -> NodeRecord
removeTrustedPeer name node =
  node { nodeTrustedPeers = filter (/= name) (nodeTrustedPeers node) }

addUnique :: Eq a => a -> [a] -> [a]
addUnique value values
  | value `elem` values = values
  | otherwise = values ++ [value]

printNode :: NodeRecord -> IO ()
printNode node =
  RW.putStrLn
    (nodeName node
      ++ "  instance="
      ++ nodeInstanceId node
      ++ "  host="
      ++ nodeHostAddress node
      ++ "  port="
      ++ show (nodeDaemonPort node)
      ++ "  peers="
      ++ show (nodeTrustedPeers node))

printServer :: ServerRecord -> IO ()
printServer server =
  RW.putStrLn
    (serverName server
      ++ "  node="
      ++ serverNodeName server
      ++ "  port="
      ++ show (serverPort server)
      ++ "  command="
      ++ serverCommand server)

loadSshSession :: String -> IO SshSession
loadSshSession instanceId = do
  env <- loadConfiguredEnv
  status <- describeHostId env instanceId
  hostAddress <-
    maybe
      (fail ("Instance has no public address yet: " ++ instanceId))
      pure
      (hostStatusPublicAddress status)
  keyName <- maybe "aws-host-proof-key" id <$> lookupEnv "AWS_HOST_KEY_NAME"
  userName <- maybe "ec2-user" id <$> lookupEnv "AWS_HOST_SSH_USER"
  key <- ensureKey env keyName
  connectSession hostAddress userName (keyPath key)

loadNodeSshSession :: NodeRecord -> IO SshSession
loadNodeSshSession node = do
  localKey <- nodeKeyMaterialPath (nodeKeyName node)
  hasLocalKey <- doesFileExist localKey
  resolvedKey <-
    if hasLocalKey
      then pure localKey
      else do
        env <- loadConfiguredEnv
        keyPath <$> ensureKey env (nodeKeyName node)
  connectSession (nodeHostAddress node) (nodeSshUser node) resolvedKey

nodeKeyMaterialPath :: String -> IO FilePath
nodeKeyMaterialPath keyName0 = do
  appDir <- getAppUserDataDirectory "aws-host"
  pure (appDir </> "keys" </> (keyName0 ++ ".pem"))

remoteHome :: SshSession -> FilePath
remoteHome session = "/home/" ++ sshUserName session

loadDaemonPort :: IO Int
loadDaemonPort = do
  maybePort <- lookupEnv "AWS_HOST_DAEMON_PORT"
  case maybePort of
    Nothing -> pure 4000
    Just raw ->
      case reads raw of
        [(port, "")] -> pure port
        _ -> fail ("AWS_HOST_DAEMON_PORT must be an integer: " ++ raw)

loadRootVolumeGb :: IO Int
loadRootVolumeGb = do
  maybeSize <- lookupEnv "AWS_HOST_ROOT_GB"
  case maybeSize of
    Nothing -> pure 20
    Just raw ->
      case reads raw of
        [(sizeGb, "")] | sizeGb >= 8 -> pure sizeGb
        _ -> fail ("AWS_HOST_ROOT_GB must be an integer >= 8: " ++ raw)

parsePortText :: String -> String -> IO Int
parsePortText label raw =
  case reads raw of
    [(port, "")] | port > 0 && port <= 65535 -> pure port
    _ -> fail (label ++ " must be an integer from 1 to 65535: " ++ raw)

syncNodeNetworkConfig :: NodeRegistry -> NodeRecord -> IO ()
syncNodeNetworkConfig registry node = do
  let peers = mapMaybeByName (nodeTrustedPeers node) (registryNodes registry)
      payload =
        Aeson.object
          [ "self" Aeson..= nodeName node
          , "hostAddress" Aeson..= nodeHostAddress node
          , "daemonPort" Aeson..= nodeDaemonPort node
          , "trustedPeers" Aeson..= map nodePeerJson peers
          ]
  tempDir <- getTemporaryDirectory
  let localPath = tempDir </> ("aws-host-network-" ++ nodeName node ++ ".json")
  RW.writeFileLazyBytes localPath (Aeson.encode payload)
  session <- loadNodeSshSession node
  _ <- runRemoteCommand session "mkdir -p ~/aws-host-deploy"
  copyFiles session localPath "~/aws-host-deploy/network.json"
  RW.putStrLn ("synced network config to " ++ nodeName node)

nodePeerJson :: NodeRecord -> Aeson.Value
nodePeerJson node =
  Aeson.object
    [ "name" Aeson..= nodeName node
    , "hostAddress" Aeson..= nodeHostAddress node
    , "daemonPort" Aeson..= nodeDaemonPort node
    ]

mapMaybeByName :: [String] -> [NodeRecord] -> [NodeRecord]
mapMaybeByName [] _ = []
mapMaybeByName (name:names) nodes0 =
  case findByName nodeName name nodes0 of
    Just node -> node : mapMaybeByName names nodes0
    Nothing -> mapMaybeByName names nodes0

remoteGhcupBootstrapCommand :: String
remoteGhcupBootstrapCommand =
  "set -e; "
    ++ "if command -v dnf >/dev/null 2>&1; then "
    ++ "sudo dnf install -y gcc gcc-c++ gmp-devel make tar xz perl zlib-devel ncurses-compat-libs; "
    ++ "fi; "
    ++ "if ! command -v ghcup >/dev/null 2>&1; then "
    ++ "curl -fsSL https://get-ghcup.haskell.org -o /tmp/bootstrap-haskell.sh; "
    ++ "BOOTSTRAP_HASKELL_NONINTERACTIVE=1 BOOTSTRAP_HASKELL_MINIMAL=1 sh /tmp/bootstrap-haskell.sh; "
    ++ "fi; "
    ++ "export PATH=$HOME/.ghcup/bin:$PATH; "
    ++ "mkdir -p $HOME/aws-host-tmp; "
    ++ "export TMPDIR=$HOME/aws-host-tmp; "
    ++ "if [ -d $HOME/.ghcup/ghc/9.6.7 ] && [ ! -x $HOME/.ghcup/ghc/9.6.7/bin/ghc ]; then rm -rf $HOME/.ghcup/ghc/9.6.7; fi; "
    ++ "ghcup install ghc recommended; "
    ++ "ghcup set ghc recommended; "
    ++ "ghcup install cabal recommended; "
    ++ "cabal update"

remoteHaskellVersionCommand :: String
remoteHaskellVersionCommand =
  "set -e; "
    ++ "if [ -f \"$HOME/.ghcup/env\" ]; then . \"$HOME/.ghcup/env\"; fi; "
    ++ "export PATH=$HOME/.ghcup/bin:$PATH; "
    ++ "echo GHCUP=$(command -v ghcup); ghcup --version; "
    ++ "echo GHC=$(command -v ghc); ghc --version; "
    ++ "echo CABAL=$(command -v cabal); cabal --version"

remoteNixBootstrapCommand :: String
remoteNixBootstrapCommand =
  "set -e; "
    ++ "if ! command -v nix-store >/dev/null 2>&1; then "
    ++ "curl -L https://nixos.org/nix/install | sh; "
    ++ "fi"

startRemoteDaemon :: SshSession -> Int -> FilePath -> FilePath -> IO String
startRemoteDaemon session port remoteBin remoteLog =
  runRemoteCommand
    session
    ("set -e; "
      ++ "pid_file="
      ++ shellQuote (remoteDaemonPid session)
      ++ "; config_file="
      ++ shellQuote (remoteHome session ++ "/aws-host-deploy/daemon.config")
      ++ "; log_file="
      ++ shellQuote remoteLog
      ++ "; "
      ++ "mkdir -p $(dirname \"$pid_file\") $(dirname \"$log_file\"); "
      ++ "if [ -f \"$pid_file\" ] && kill -0 $(cat \"$pid_file\") >/dev/null 2>&1; then kill $(cat \"$pid_file\") || true; fi; "
      ++ "pgrep -f "
      ++ shellQuote (remoteBin ++ "/daemon-transport-verification$")
      ++ " | xargs -r kill >/dev/null 2>&1 || true; "
      ++ "printf '%s\\n' 'TcpServer {tcpPort = "
      ++ show port
      ++ "}' > \"$config_file\"; "
      ++ "nohup "
      ++ remoteBin
      ++ "/daemon-transport-verification < \"$config_file\" > \"$log_file\" 2>&1 & "
      ++ "echo $! > \"$pid_file\"; "
      ++ "echo daemon pid: $(cat \"$pid_file\"); "
      ++ "echo daemon pid file: \"$pid_file\"; "
      ++ "echo daemon log: \"$log_file\"")

stopRemoteDaemon :: SshSession -> IO String
stopRemoteDaemon session =
  runRemoteCommand
    session
    ("pid_file="
      ++ shellQuote (remoteDaemonPid session)
      ++ "; daemon_exe="
      ++ shellQuote (remoteHome session ++ "/aws-host-deploy/bin/daemon-transport-verification")
      ++ "; "
      ++ "if [ -f \"$pid_file\" ]; then "
      ++ "pid=$(cat \"$pid_file\"); "
      ++ "if kill -0 \"$pid\" >/dev/null 2>&1; then kill \"$pid\"; echo stopped daemon pid: \"$pid\"; "
      ++ "else echo stale daemon pid: \"$pid\"; fi; "
      ++ "else echo no daemon pid file: \"$pid_file\"; fi; "
      ++ "pids=$(pgrep -f \"$daemon_exe$\" || true); "
      ++ "if [ -n \"$pids\" ]; then echo \"$pids\" | xargs -r kill; echo stopped daemon by executable: \"$daemon_exe\"; "
      ++ "else echo no daemon process for executable: \"$daemon_exe\"; fi; "
      ++ "rm -f \"$pid_file\"; echo removed daemon pid file: \"$pid_file\"")

remoteDaemonPid :: SshSession -> FilePath
remoteDaemonPid session = remoteHome session ++ "/aws-host-deploy/daemon.pid"

buildNixClosureWithWsl :: IO FilePath
buildNixClosureWithWsl = do
  maybeAttr <- lookupEnv "AWS_HOST_NIX_ATTR"
  let attr = maybe ".#daemon-transport-verification" id maybeAttr
  result <-
    runProcessChecked
      "wsl.exe"
      [ "sh"
      , "-lc"
      , "cd /mnt/c/Users/guyas/Desktop/my_code/aws-host && nix build "
          ++ attr
          ++ " --print-out-paths --no-link"
      ]
  case reverse (lines result) of
    path:_ -> pure path
    [] -> fail "nix build produced no store path"

copyNixClosureWithWsl :: SshSession -> FilePath -> IO ()
copyNixClosureWithWsl session storePath = do
  let remote = sshUserName session ++ "@" ++ sshHostAddress session
      sshOpts =
        "-i "
          ++ shellQuote (toWslPath (sshKeyPath session))
          ++ " -o BatchMode=yes -o StrictHostKeyChecking=accept-new"
      command =
        "NIX_SSHOPTS="
          ++ shellQuote sshOpts
          ++ " nix-copy-closure --to --gzip --use-substitutes "
          ++ shellQuote remote
          ++ " "
          ++ shellQuote storePath
  _ <- runProcessChecked "wsl.exe" ["sh", "-lc", command]
  pure ()

runProcessChecked :: FilePath -> [String] -> IO String
runProcessChecked command args = do
  (exitCode, stdoutText, stderrText) <- Cmd.readProcessWithExitCode command args ""
  case exitCode of
    ExitSuccess -> pure stdoutText
    ExitFailure code ->
      fail
        (unlines
          [ command ++ " exited with code " ++ show code
          , "args: " ++ unwords args
          , "stdout: " ++ stdoutText
          , "stderr: " ++ stderrText
          ])

toWslPath :: FilePath -> FilePath
toWslPath path =
  case path of
    drive:':':'\\':rest -> "/mnt/" ++ [toLowerAscii drive] ++ "/" ++ map slash rest
    _ -> map slash path
  where
    slash '\\' = '/'
    slash char = char

toLowerAscii :: Char -> Char
toLowerAscii char
  | char >= 'A' && char <= 'Z' = toEnum (fromEnum char + 32)
  | otherwise = char

shellQuote :: String -> String
shellQuote value = "'" ++ concatMap escape value ++ "'"
  where
    escape '\'' = "'\\''"
    escape char = [char]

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

usageText :: String
usageText = unlines
  [ "aws-host-cli setup-env"
  , "aws-host-cli check-env"
  , "aws-host-cli current-host"
  , "aws-host-cli nodes"
  , "aws-host-cli node-add-current <name>"
  , "aws-host-cli node-add <name> <instance-id> <host>"
  , "aws-host-cli node-remove <name>"
  , "aws-host-cli node-ping <name>"
  , "aws-host-cli node-ssh-check <name>"
  , "aws-host-cli setup-node-haskell <name>"
  , "aws-host-cli deploy-source-node <name>"
  , "aws-host-cli refresh-source-node <name>"
  , "aws-host-cli deploy-buttons-node <name>"
  , "aws-host-cli deploy-controller-node <name>"
  , "aws-host-cli stop-node-daemon <name>"
  , "aws-host-cli trust-node <from> <to>"
  , "aws-host-cli sync-network-config"
  , "aws-host-cli servers"
  , "aws-host-cli server-add <name> <node> <port> <command>"
  , "aws-host-cli server-ping <name>"
  , "aws-host-cli remote-buttons <node> <remote-folder-or-file>"
  , "aws-host-cli remote-buttons-clean <node> <remote-folder-or-file>"
  , "aws-host-cli remote-buttons-env <node> <remote-folder-or-file> <NAME=value>..."
  , "aws-host-cli terminate-node <name>"
  , "aws-host-cli create"
  , "aws-host-cli status [instance-id]"
  , "aws-host-cli ssh-check [instance-id]"
  , "aws-host-cli setup-remote-haskell [instance-id]"
  , "aws-host-cli open-daemon-port"
  , "aws-host-cli deploy-source [instance-id]"
  , "aws-host-cli deploy-nix [instance-id]"
  , "aws-host-cli verify-daemon <host>"
  , "aws-host-cli start <instance-id>"
  , "aws-host-cli stop <instance-id>"
  , "aws-host-cli terminate <instance-id>"
  , ""
  , "Setup installs AWS CLI with winget first, then falls back to the official AWSCLIV2.msi endpoint."
  , "Check-env verifies AWS CLI, config loading, credentials, region, and SSM access without creating resources."
  , "Node and server registries live in %APPDATA%\\aws-host."
  , ""
  , "Create command env overrides: AWS_HOST_AMI, AWS_HOST_INSTANCE_TYPE, AWS_HOST_ROOT_GB, AWS_HOST_SECURITY_GROUP, AWS_HOST_KEY_NAME, AWS_HOST_NAME, AWS_HOST_CONFIG"
  , "Deploy env overrides: AWS_HOST_KEY_NAME, AWS_HOST_SSH_USER, AWS_HOST_DAEMON_PORT, AWS_HOST_NIX_ATTR"
  ]
