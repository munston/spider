module Main where

import qualified Accelerator
import System.Environment
import qualified ReadWriteAndType as RW

main :: IO ()
main = do
  args <- getArgs
  case args of
    option : rest -> Accelerator.go option rest >>= RW.putStr
    [] -> Accelerator.go "--list" [] >>= RW.putStr
