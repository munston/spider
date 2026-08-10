-- generated-by: gofur codegen 0.1
module Main where

import System.Environment
import qualified GoogleCloudConsole
import qualified ReadWriteAndType as RW

main :: IO ()
main = getArgs >>= dispatch . normalizeArgs

normalizeArgs :: [String] -> [String]
normalizeArgs [single] = words single
normalizeArgs args = args

dispatch :: [String] -> IO ()
dispatch (option : args) = GoogleCloudConsole.go option args >>= RW.putStrLn >> return ()
dispatch [] = fail "missing gofur option"
