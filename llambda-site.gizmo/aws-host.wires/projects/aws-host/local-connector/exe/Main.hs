-- generated-by: gofur codegen 0.1
module Main where

import System.Environment
import qualified LlambdaConnector
import qualified ReadWriteAndType as RW

main :: IO ()
main = getArgs >>= dispatch . normalizeArgs

normalizeArgs :: [String] -> [String]
normalizeArgs [single] = words single
normalizeArgs args = args

dispatch :: [String] -> IO ()
dispatch (option : args) = LlambdaConnector.go option args >>= RW.putStrLn >> return ()
dispatch [] = fail "missing gofur option"
