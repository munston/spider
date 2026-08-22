-- generated-by: gofur codegen 0.1
module Main where

import System.Environment
import System.IO
import qualified LlambdaMicron
import qualified ReadWriteAndType as RW

-- | Micron almost always runs with its output piped into the connector, and a
-- piped stdout is block buffered by default: every stage line would sit in the
-- buffer until the process exited, so the connector showed "starting
-- llambda-micron" and then nothing for the whole run, whether the run was
-- working or wedged.
--
-- Setting this here rather than in the library is deliberate. Micron calls
-- OperationsHost as a library, so it never runs that executable's own main and
-- never inherited the same fix made there.
main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  getArgs >>= dispatch . normalizeArgs

normalizeArgs :: [String] -> [String]
normalizeArgs [single] = words single
normalizeArgs args = args

dispatch :: [String] -> IO ()
dispatch (option : args) = LlambdaMicron.go option args >>= RW.putStrLn >> return ()
dispatch [] = fail "missing gofur option"
