module Elliot.HsContract where

import Data.Char
import Data.List

-- Elliot land gate: mirror wires HsParse shielding rules on post-patch source.
rejectShieldingSource :: FilePath -> String -> Either String ()
rejectShieldingSource path text =
  case shieldingErrors path text of
    [] -> Right ()
    errs -> Left (unlines (map ((path ++ ": ") ++) errs))

shieldingErrors :: FilePath -> String -> [String]
shieldingErrors path text =
  let lines' = lines text
      numbered = zip [1 :: Int ..] lines'
      moduleBlock = takeModuleBlock numbered
      moduleErrors = checkModuleBlock moduleBlock
      importErrors = concatMap checkImportStatement (extractImportStatements lines')
   in moduleErrors ++ importErrors

checkModuleBlock :: Maybe (Int, [String]) -> [String]
checkModuleBlock Nothing = []
checkModuleBlock (Just (lineNumber, blockLines))
  | hasExportShielding blockLines =
      [prefixed lineNumber "module export shielding is not allowed (use `module Name where`)"]
  | otherwise = []

hasExportShielding :: [String] -> Bool
hasExportShielding blockLines =
  let blockText = unwords (map trim blockLines)
   in case dropModulePrefix blockText of
        Just rest -> '(' `elem` rest
        Nothing -> False

dropModulePrefix :: String -> Maybe String
dropModulePrefix value =
  let trimmed = dropWhile isSpace value
   in if "module " `isPrefixOf` trimmed
        then
          let after = dropWhile isSpace (drop 6 trimmed)
              (_name, rest) = break isSpace after
           in Just (dropWhile isSpace rest)
        else Nothing

takeModuleBlock :: [(Int, String)] -> Maybe (Int, [String])
takeModuleBlock numbered =
  case dropWhile (null . trim . snd) numbered of
    [] -> Nothing
    content ->
      case dropWhile (not . ("module " `isPrefixOf`) . trim . snd) content of
        [] -> Nothing
        (moduleLine, moduleText) : after ->
          let block =
                if moduleLineHasTrailingWhere (trim moduleText)
                  then [moduleText]
                  else
                    moduleText
                      : map snd (takeWhile (not . isModuleWhereLine . snd) after)
           in Just (moduleLine, block)

moduleLineHasTrailingWhere :: String -> Bool
moduleLineHasTrailingWhere line =
  if "module " `isPrefixOf` line
    then
      let after = dropWhile isSpace (drop 6 line)
          (_name, rest) = break isSpace after
          tail = dropWhile isSpace rest
       in tail == "where" || tail == "where)" || "where" `isPrefixOf` tail
    else False

isModuleWhereLine :: String -> Bool
isModuleWhereLine line =
  let value = trim line
   in value == "where" || value == "where)" || moduleLineHasTrailingWhere value

extractImportStatements :: [String] -> [(Int, String)]
extractImportStatements lines' =
  go 1 lines'
  where
    go _ [] = []
    go lineNumber (line : rest)
      | "import " `isPrefixOf` trim line =
          let (chunk, remaining) = spanImportChunk (line : rest)
              endLine = lineNumber + length chunk
           in (lineNumber, unwords (map trim chunk)) : go endLine remaining
      | otherwise = go (lineNumber + 1) rest

spanImportChunk :: [String] -> ([String], [String])
spanImportChunk [] = ([], [])
spanImportChunk lines'@(first : rest) =
  let (acc, _) = go [first] (parenBalance first) rest
   in (acc, drop (length acc) lines')
  where
    go chunk 0 [] = (chunk, 0)
    go chunk bal [] = (chunk, bal)
    go chunk bal (line : more)
      | bal > 0 = go (chunk ++ [line]) (bal + parenBalance line) more
      | continuesImport line = go (chunk ++ [line]) (bal + parenBalance line) more
      | otherwise = (chunk, bal)
    continuesImport line =
      let trimmed = trim line
       in not (null trimmed)
            && not ("import " `isPrefixOf` trimmed)
            && (maybe False isSpace (safeHead line) || "(" `isPrefixOf` trimmed)
    safeHead [] = Nothing
    safeHead (c : _) = Just c

parenBalance :: String -> Int
parenBalance line = length (filter (== '(') line) - length (filter (== ')') line)

checkImportStatement :: (Int, String) -> [String]
checkImportStatement (lineNumber, stmt)
  | " hiding" `isInfixOf` stmt =
      [prefixed lineNumber "import hiding is not allowed"]
  | restrictedImportList stmt =
      [prefixed lineNumber "restricted import list is not allowed (import without parentheses)"]
  | otherwise = []

restrictedImportList :: String -> Bool
restrictedImportList stmt =
  let trimmed = trim stmt
      afterImport = dropWhile isSpace (drop 6 trimmed)
      afterQual = dropLeadingQualifiers afterImport
   in case break (== '(') afterQual of
        (_, '(' : _) -> True
        _ -> False

dropLeadingQualifiers :: String -> String
dropLeadingQualifiers value =
  case dropWhile isSpace value of
    "qualified" -> dropLeadingQualifiers (dropWhile isSpace (drop 9 value))
    "safe" -> dropLeadingQualifiers (dropWhile isSpace (drop 4 value))
    rest -> rest

prefixed :: Int -> String -> String
prefixed lineNumber message = "line " ++ show lineNumber ++ ": " ++ message

trim :: String -> String
trim = f . f
  where
    f = reverse . dropWhile isSpace