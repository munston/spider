module DaemonTransportVerification where

respondVerification :: String -> String
respondVerification input
  | input == "halt" = "__CLOSE__"
  | input == "ping" = "pong"
  | otherwise = "daemon-verification: " ++ input
