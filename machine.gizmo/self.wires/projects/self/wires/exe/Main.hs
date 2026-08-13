-- generated-by: gofur codegen 0.1
module Main where

import System.Environment
import System.Exit
import qualified Wires
import qualified Wires.CabalEmit as CabalEmit
import qualified ReadWriteAndType as RW

main :: IO ()
main = getArgs >>= dispatch . normalizeArgs

normalizeArgs :: [String] -> [String]
normalizeArgs [single] = words single
normalizeArgs args = args

dispatch :: [String] -> IO ()
dispatch ("cabal-exec" : args) =
  CabalEmit.cabalExecExitCode args >>= exitWith
dispatch (option : args) = Wires.go option args >>= RW.putStrLn >> return ()
dispatch [] = fail "missing gofur option"
