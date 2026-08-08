{-# LANGUAGE TypeApplications #-}
module Main where

import ServerLib
import qualified Transport.TCP as TCP

main :: IO ()
main = defaultMain @TCP.TcpH
