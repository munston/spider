module Cloudflare.Result where

data Result
  = Ok String
  | Failed String
  deriving (Show, Eq)

isOk :: Result -> Bool
isOk (Ok _) = True
isOk (Failed _) = False

renderResult :: Result -> String
renderResult (Ok msg) = "OK: " ++ msg
renderResult (Failed msg) = "ERROR: " ++ msg
