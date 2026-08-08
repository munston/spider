module Elliot.HsText
where

import Data.Char

trimBlock :: String -> String
trimBlock = reverse . dropWhile isSpace . reverse . dropWhile isSpace

trimLine :: String -> String
trimLine = dropWhile isSpace

prefixOf :: String -> String -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (x : xs) (y : ys) = x == y && prefixOf xs ys

joinWith :: String -> [String] -> String
joinWith _ [] = ""
joinWith _ [x] = x
joinWith sep (x : xs) = x ++ sep ++ joinWith sep xs

isTopLevelLine :: String -> Bool
isTopLevelLine line =
  case line of
    [] -> False
    ' ' : _ -> False
    '\t' : _ -> False
    _ -> True

isSkippableTopLine :: String -> Bool
isSkippableTopLine line =
  let t = trimLine line
   in null t || "--" `prefixOf` t || "{-" `prefixOf` t || "{-#" `prefixOf` t

lineCount :: String -> Int
lineCount text = length (lines text)

-- cog fixture edit marker
