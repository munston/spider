module Merlin.Scan.Shielding where

import Data.Char
import Data.List
import Merlin.Types
import System.FilePath

isHsSource :: FilePath -> Bool
isHsSource file = any (`isSuffixOf` file) [".hs", ".lhs"]

scanShieldingLine :: FilePath -> FilePath -> [Int] -> Int -> String -> [Issue]
scanShieldingLine root file continuations n line
  | not (isHsSource file) = []
  | "merlin: allow" `isInfixOf` map toLower line = []
  | otherwise =
      [ issue Error "import-shielding" | importShieldingLine (n `elem` continuations) line ]
        ++ [ issue Error "export-shielding" | exportShieldingLine line ]
  where
    rel = makeRelative root file
    issue sev rule = Issue rel n sev rule line

importShieldingLine :: Bool -> String -> Bool
importShieldingLine continuesImport line =
  importHidingLine line
    || restrictedImportLine line
    || (continuesImport && importContinuationRestricted line)

-- | Line numbers that continue an unfinished import statement.
--
-- A restricted import list may wrap, and then the parentheses sit on lines
-- that carry no `import` keyword of their own. Those lines can only be
-- recognised by tracking the statement across the file: judged alone, an
-- indented line holding a parenthesis is indistinguishable from ordinary
-- code, which is most of it. Scanning without this returns the whole file.
-- The open-paren may sit on the line after the module name, so a balance of
-- zero does not mean the statement ended; the indentation does. This mirrors
-- the continuation rule in Wires.HsParse, which is the canonical parser.
importContinuationLines :: [String] -> [Int]
importContinuationLines = go 1 False 0
  where
    go _ _ _ [] = []
    go n inImport balance (line : rest)
      | balance > 0 = n : go (n + 1) True (balance + parenBalance line) rest
      | inImport && continuationLine line = n : go (n + 1) True (parenBalance line) rest
      | importStartLine line = go (n + 1) True (parenBalance line) rest
      | otherwise = go (n + 1) False 0 rest

continuationLine :: String -> Bool
continuationLine line =
  let trimmed = trim line
   in not (null trimmed)
        && not (importStartLine line)
        && (maybe False isSpace (safeHead line) || "(" `isPrefixOf` trimmed)

importStartLine :: String -> Bool
importStartLine line =
  let trimmed = trim line
   in "import " `isPrefixOf` trimmed || "import\t" `isPrefixOf` trimmed

parenBalance :: String -> Int
parenBalance line = length (filter (== '(') line) - length (filter (== ')') line)

importHidingLine :: String -> Bool
importHidingLine line =
  let trimmed = trim line
   in ("import " `isPrefixOf` trimmed || "import\t" `isPrefixOf` trimmed)
        && " hiding" `isInfixOf` line

restrictedImportLine :: String -> Bool
restrictedImportLine line =
  let trimmed = trim line
   in if "import " `isPrefixOf` trimmed || "import\t" `isPrefixOf` trimmed
        then restrictedImportList trimmed
        else False

importContinuationRestricted :: String -> Bool
importContinuationRestricted line =
  let trimmed = trim line
   in not (null trimmed)
        && not ("import " `isPrefixOf` trimmed)
        && not ("import\t" `isPrefixOf` trimmed)
        && ('(' `elem` line)
        && maybe False isSpace (safeHead line)

exportShieldingLine :: String -> Bool
exportShieldingLine line =
  let trimmed = trim line
   in if "module " `isPrefixOf` trimmed
        then
          let after = dropWhile isSpace (drop 6 trimmed)
              (_name, rest) = break isSpace after
           in '(' `elem` dropWhile isSpace rest
        else False

restrictedImportList :: String -> Bool
restrictedImportList stmt =
  let afterImport = dropWhile isSpace (dropWhile (/= ' ') stmt)
      afterQual = dropLeadingQualifiers (dropWhile isSpace afterImport)
   in case break (== '(') afterQual of
        (_, '(' : _) -> True
        _ -> False

dropLeadingQualifiers :: String -> String
dropLeadingQualifiers value =
  case dropWhile isSpace value of
    "qualified" -> dropLeadingQualifiers (dropWhile isSpace (drop 9 value))
    "safe" -> dropLeadingQualifiers (dropWhile isSpace (drop 4 value))
    rest -> rest

safeHead :: String -> Maybe Char
safeHead [] = Nothing
safeHead (c : _) = Just c

trim :: String -> String
trim = f . f
  where
    f = reverse . dropWhile isSpace