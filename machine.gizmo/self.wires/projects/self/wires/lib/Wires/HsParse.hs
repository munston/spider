{-# LANGUAGE LambdaCase #-}
module Wires.HsParse where

import Data.Char
import Data.List
import System.FilePath

data ParsedHsHeader = ParsedHsHeader
  { parsedFile :: FilePath,
    parsedModuleName :: String,
    parsedImports :: [String],
    parsedErrors :: [String]
  }
  deriving (Eq, Show)

headerModuleName :: ParsedHsHeader -> String
headerModuleName = parsedModuleName

headerImportModules :: ParsedHsHeader -> [String]
headerImportModules = parsedImports

headerShieldingErrors :: ParsedHsHeader -> [String]
headerShieldingErrors = parsedErrors

formatParsedErrors :: ParsedHsHeader -> [String]
formatParsedErrors parsed =
  map ((normalise (parsedFile parsed) ++ ": ") ++) (parsedErrors parsed)

parseHsHeader :: FilePath -> String -> ParsedHsHeader
parseHsHeader path text =
  let lines' = lines text
      numbered = zip [1 :: Int ..] lines'
      languageErrors = concatMap checkLanguagePragma numbered
      moduleBlock = takeModuleBlock numbered
      moduleErrors = checkModuleBlock moduleBlock
      importStmts = extractImportStatements lines'
      importErrors = concatMap checkImportStatement importStmts
      moduleName =
        case moduleBlock of
          Nothing -> ""
          Just (_, blockLines) -> maybe "" id (parseModuleNameFromBlock blockLines)
      imports = map (parseImportModule . snd) importStmts
      errors = languageErrors ++ moduleErrors ++ importErrors
   in ParsedHsHeader path moduleName imports errors

checkLanguagePragma :: (Int, String) -> [String]
checkLanguagePragma (lineNumber, line)
  | "{-# LANGUAGE" `isPrefixOf` trim line && "#-}" `notElem` words line =
      [prefixed lineNumber "multiline LANGUAGE pragmas are not supported"]
  | otherwise = []

checkModuleBlock :: Maybe (Int, [String]) -> [String]
checkModuleBlock Nothing = ["missing module declaration"]
checkModuleBlock (Just (lineNumber, blockLines))
  | null (parseModuleNameFromBlock blockLines) =
      [prefixed lineNumber "module declaration is missing a module name"]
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

parseModuleNameFromBlock :: [String] -> Maybe String
parseModuleNameFromBlock blockLines =
  case blockLines of
    [] -> Nothing
    firstLine : _ ->
      let trimmed = trim firstLine
       in if "module " `isPrefixOf` trimmed
            then
              let after = dropWhile isSpace (drop 6 trimmed)
                  name = takeWhile moduleNameChar after
               in if null name then Nothing else Just name
            else Nothing

takeModuleBlock :: [(Int, String)] -> Maybe (Int, [String])
takeModuleBlock numbered =
  case findModuleStart (dropLeadingPreambleNumbered numbered) of
    Nothing -> Nothing
    Just (lineNumber, blockLines) ->
      if null blockLines then Nothing else Just (lineNumber, blockLines)
  where
    findModuleStart [] = Nothing
    findModuleStart content =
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

dropLeadingPreambleNumbered :: [(Int, String)] -> [(Int, String)]
dropLeadingPreambleNumbered [] = []
dropLeadingPreambleNumbered ((lineNumber, line) : rest)
  | null (trim line) = dropLeadingPreambleNumbered rest
  | "{-#" `isPrefixOf` trim line = dropLeadingPreambleNumbered rest
  | "{-|" `isPrefixOf` trim line = dropAfterHaddockNumbered rest
  | "--" `isPrefixOf` trim line = dropLeadingPreambleNumbered rest
  | otherwise = (lineNumber, line) : rest
  where
    dropAfterHaddockNumbered [] = []
    dropAfterHaddockNumbered ((_, x) : xs)
      | "-}" `isInfixOf` x = xs
      | otherwise = dropAfterHaddockNumbered xs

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

parseImportModule :: String -> String
parseImportModule stmt =
  let tokens = words stmt
      afterImport = drop 1 tokens
      afterQual =
        case afterImport of
          "qualified" : rest -> dropLeadingQualifierWords rest
          "safe" : rest -> dropLeadingQualifierWords rest
          rest -> rest
   in case afterQual of
        [] -> ""
        name : _ -> takeWhile moduleNameChar name
  where
    dropLeadingQualifierWords ("qualified" : rest) = dropLeadingQualifierWords rest
    dropLeadingQualifierWords rest = rest

moduleNameChar :: Char -> Bool
moduleNameChar c = isAlphaNum c || c == '.' || c == '_'

prefixed :: Int -> String -> String
prefixed lineNumber message = "line " ++ show lineNumber ++ ": " ++ message

trim :: String -> String
trim = f . f
  where
    f = reverse . dropWhile isSpace