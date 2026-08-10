module SshAccessInterface where

import System.Exit
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
data SshSession =
  SshSession
    { sshHostAddress :: String
    , sshUserName :: String
    , sshKeyPath :: FilePath
    }
  deriving (Eq, Show)

connectSession :: String -> String -> FilePath -> IO SshSession
connectSession hostAddress userName keyPath = pure (SshSession hostAddress userName keyPath)

copyFiles :: SshSession -> FilePath -> FilePath -> IO ()
copyFiles session localPath remotePath = do
  _ <- runChecked "scp" (sshOptions session ++ ["-r", localPath, remoteTarget session remotePath])
  pure ()

runRemoteCommand :: SshSession -> String -> IO String
runRemoteCommand session command =
  runChecked "ssh" (sshOptions session ++ [remoteLogin session, command])

buildWithCabal :: SshSession -> FilePath -> IO String
buildWithCabal session projectPath =
  runRemoteCommand session ("cd " ++ shellQuote projectPath ++ " && cabal v2-build")

startRemoteProcess :: SshSession -> String -> IO String
startRemoteProcess session processCommand =
  runRemoteCommand session ("nohup " ++ processCommand ++ " > aws-host-process.log 2>&1 &")

stopRemoteProcess :: SshSession -> String -> IO String
stopRemoteProcess session processName =
  runRemoteCommand session ("pkill -f " ++ shellQuote processName)

retrieveRemoteLog :: SshSession -> FilePath -> IO String
retrieveRemoteLog session remotePath =
  runRemoteCommand session ("cat " ++ shellQuote remotePath)

sshOptions :: SshSession -> [String]
sshOptions session =
  [ "-i"
  , sshKeyPath session
  , "-o"
  , "BatchMode=yes"
  , "-o"
  , "ConnectTimeout=20"
  , "-o"
  , "StrictHostKeyChecking=accept-new"
  ]

remoteLogin :: SshSession -> String
remoteLogin session = sshUserName session ++ "@" ++ sshHostAddress session

remoteTarget :: SshSession -> FilePath -> String
remoteTarget session remotePath = remoteLogin session ++ ":" ++ remotePath

runChecked :: FilePath -> [String] -> IO String
runChecked command args = do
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

shellQuote :: String -> String
shellQuote value = "'" ++ concatMap escape value ++ "'"
  where
    escape '\'' = "'\\''"
    escape char = [char]
