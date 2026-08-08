module Elliot.Repl
where

import Control.Monad.IO.Class
import System.Console.Haskeline
import System.IO

data ReplStep
  = ReplContinue
  | ReplStop String

type ReplInput = InputT IO

data ReplConfig = ReplConfig
  { replGreeting :: String,
    replPrompt :: IO String,
    replComplete :: String -> String -> IO [String],
    replHandle :: String -> ReplInput ReplStep
  }

runRepl :: ReplConfig -> IO String
runRepl config = do
  hSetBuffering stdout NoBuffering
  putStrLn (replGreeting config)
  runInputT (replSettings config) (loop config)

replSettings :: ReplConfig -> Settings IO
replSettings config =
  setComplete (completeWordWithPrev Nothing " \t" completeWordFromConfig) defaultSettings
  where
    completeWordFromConfig :: String -> String -> IO [Completion]
    completeWordFromConfig beforeReversed prefix = do
      candidates <- replComplete config beforeReversed prefix
      pure [simpleCompletion candidate | candidate <- candidates]

loop :: ReplConfig -> ReplInput String
loop config = step
  where
    step = do
      prompt <- liftIO (replPrompt config)
      maybeLine <- getInputLine prompt
      case maybeLine of
        Nothing -> pure "repl closed"
        Just line -> do
          outcome <- replHandle config line
          case outcome of
            ReplStop message -> pure message
            ReplContinue -> step

promptLine :: String -> ReplInput (Maybe String)
promptLine = getInputLine
