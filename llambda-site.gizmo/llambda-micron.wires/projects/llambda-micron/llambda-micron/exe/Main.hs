module Main where

import System.Environment
import qualified LlambdaMicron

main :: IO ()
main = getArgs >>= LlambdaMicron.run >>= putStr
