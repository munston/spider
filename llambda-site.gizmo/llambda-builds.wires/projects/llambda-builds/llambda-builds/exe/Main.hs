module Main where

import System.Environment
import qualified LlambdaBuilds

main :: IO ()
main = getArgs >>= LlambdaBuilds.run >>= putStr
