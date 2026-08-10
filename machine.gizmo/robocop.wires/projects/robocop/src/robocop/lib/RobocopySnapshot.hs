module RobocopySnapshot where

import System.Exit
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
-- | Result of invoking @robocopy@.
--
-- This is intentionally minimal for now; later iterations will expand it
-- to capture the richer information that robocopy reports (files copied,
-- skipped, mismatches, retry/abort conditions, etc.).
data RobocopyResult
    = RobocopySuccess
        { robocopyExitCode :: Int
        , robocopyStdout   :: String
        }
    | RobocopyFailure
        { robocopyExitCode :: Int
        , robocopyStdout   :: String
        , robocopyStderr   :: String
        }
    deriving (Show, Eq)

-- | Invoke the Windows @robocopy@ utility.
--
-- Takes the source directory, destination directory, and any extra
-- command-line arguments (e.g. file patterns or flags like @/E@), and
-- returns a parsed 'RobocopyResult'.
--
-- Robocopy uses a bitmask exit code where values 0\u20137 indicate
-- success of various kinds and values >=8 indicate at least one failure.
robocopy :: FilePath -> FilePath -> [String] -> IO RobocopyResult
robocopy src dst extraArgs = do
    (ec, out, err) <- Cmd.readProcessWithExitCode "robocopy" (src : dst : extraArgs) ""
    let code = case ec of
            ExitSuccess     -> 0
            ExitFailure n   -> n
    pure $ if code < 8
        then RobocopySuccess code out
        else RobocopyFailure code out err
