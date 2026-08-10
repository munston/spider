module Main where

import System.Environment
import qualified LlambdaBuilds
import qualified ReadWriteAndType as RW

main :: IO ()
main = getArgs >>= LlambdaBuilds.run >>= RW.putStr
