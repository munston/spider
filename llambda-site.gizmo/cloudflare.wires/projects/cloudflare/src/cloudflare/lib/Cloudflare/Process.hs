module Cloudflare.Process where

import System.Exit
import qualified ReadWriteAndType.CommandProcessor as Cmd

data CommandResult = CommandResult
  { commandName :: String
  , exitCode :: ExitCode
  , stdOutText :: String
  , stdErrText :: String
  } deriving (Show, Eq)

runCommandIn :: FilePath -> FilePath -> [String] -> IO CommandResult
runCommandIn workingDirectory exe args = do
  (code, out, err) <- Cmd.captureIn (Just workingDirectory) exe args
  pure CommandResult
    { commandName = unwords (exe : args)
    , exitCode = code
    , stdOutText = out
    , stdErrText = err
    }

commandSucceeded :: CommandResult -> Bool
commandSucceeded result =
  case exitCode result of
    ExitSuccess -> True
    ExitFailure _ -> False

renderCommandResult :: CommandResult -> String
renderCommandResult r =
  unlines
    [ "command: " ++ commandName r
    , "exit: " ++ show (exitCode r)
    , "stdout:"
    , stdOutText r
    , "stderr:"
    , stdErrText r
    ]
