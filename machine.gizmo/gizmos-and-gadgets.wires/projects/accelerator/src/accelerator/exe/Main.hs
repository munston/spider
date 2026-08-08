module Main where

import qualified Accelerator
import System.Environment

main :: IO ()
main = do
  args <- getArgs
  case args of
    option : rest -> Accelerator.go option rest >>= putStr
    [] -> Accelerator.go "--list" [] >>= putStr
