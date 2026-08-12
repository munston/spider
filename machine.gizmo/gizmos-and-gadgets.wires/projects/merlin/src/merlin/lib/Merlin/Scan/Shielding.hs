module Merlin.Scan.Shielding where

import Data.Char
import Data.List
import Merlin.Types
import System.FilePath

isHsSource :: FilePath -> Bool
isHsSource file = any (`isSuffixOf` file) [".hs", ".lhs"]

scanShieldingLine :: FilePath -> FilePath -> Int -> String -> [Issue]
scanShieldingLine root file n line
  | not (isHsSource file) = []
  | "merlin: allow" `isInfixOf` map toLower line = []
  | otherwise =
      [ issue Error "import-shielding" | importShieldingLine line ]
        ++ [ issue Error "export-shielding" | exportShieldingLine line ]
  where
    rel = makeRelative root file
    issue sev rule = Issue rel n sev rule line

importShieldingLine :: String -> Bool
importShieldingLine line =
  importHidingLine line || restrictedImportLine line || importContinuationRestricted line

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
