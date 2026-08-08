module Robocop.HsText
where

import Data.Char
import qualified Robocop.ReadWriteAndType as RW

-- | Collapse CRLF and bare CR to LF.
--
-- Kept for callers that already hold a string, but it is no longer the way text
-- enters this toolkit: normalising on read while writing back with the platform
-- default is what silently rewrote line endings. Read through
-- 'Robocop.ReadWriteAndType.readFileText' instead, which normalises the body and
-- retains the file's form so a write can restore it. The single implementation
-- lives there.
normalizeLineEndings :: String -> String
normalizeLineEndings = RW.normalizeToLf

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