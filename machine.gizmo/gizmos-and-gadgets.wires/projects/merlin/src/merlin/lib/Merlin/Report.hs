module Merlin.Report where

import Data.List
import Merlin.Types

errorCount :: [Issue] -> Int
errorCount issues = length [() | Issue _ _ Error _ _ <- issues]

warningCount :: [Issue] -> Int
warningCount issues = length [() | Issue _ _ Warning _ _ <- issues]

ruleCounts :: [Issue] -> [(String, Int)]
ruleCounts issues =
  let rules = sort [rule | Issue _ _ _ rule _ <- issues]
   in map (\rs -> (head rs, length rs)) (group rules)

renderRuleCounts :: [(String, Int)] -> String
renderRuleCounts [] = "{}"
renderRuleCounts pairs =
  "{" ++ unwords (intersperse ", " [show rule ++ ": " ++ show n | (rule, n) <- pairs]) ++ "}"
  where
    intersperse _ [] = []
    intersperse sep (x : xs) = x : concatMap (\y -> [sep, y]) xs

renderReport :: Report -> String
renderReport (Report root count issues) =
  unlines $
    [ "{",
      "  \"format\": \"LS_MERLIN_SCAN_V1\",",
      "  \"root\": " ++ show root ++ ",",
      "  \"scanned_files\": " ++ show count ++ ",",
      "  \"issue_count\": " ++ show (length issues) ++ ",",
      "  \"error_count\": " ++ show (errorCount issues) ++ ",",
      "  \"warning_count\": " ++ show (warningCount issues) ++ ",",
      "  \"rule_counts\": " ++ renderRuleCounts (ruleCounts issues) ++ ",",
      "  \"issues\": ["
    ]
      ++ renderIssues issues
      ++ ["  ]", "}"]

renderIssues :: [Issue] -> [String]
renderIssues [] = []
renderIssues xs = zipWith render [0 ..] xs
  where
    render i (Issue p n sev rule text) =
      "    {\"path\": "
        ++ show p
        ++ ", \"line\": "
        ++ show n
        ++ ", \"severity\": "
        ++ show (show sev)
        ++ ", \"rule\": "
        ++ show rule
        ++ ", \"text\": "
        ++ show text
        ++ "}"
        ++ if i == length xs - 1 then "" else ","

hasErrors :: Report -> Bool
hasErrors (Report _ _ xs) = any (\(Issue _ _ sev _ _) -> sev == Error) xs

hasWarnings :: Report -> Bool
hasWarnings (Report _ _ xs) = any (\(Issue _ _ sev _ _) -> sev >= Warning) xs

reportIssues :: Report -> [Issue]
reportIssues (Report _ _ xs) = xs

countRule :: String -> Report -> Int
countRule rule report = length [() | Issue _ _ _ r _ <- reportIssues report, r == rule]
