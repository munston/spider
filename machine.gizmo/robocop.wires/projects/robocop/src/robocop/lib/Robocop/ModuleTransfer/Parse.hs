module Robocop.ModuleTransfer.Parse
where

import Data.Char
import Robocop.ModuleTransfer.Types
import qualified ReadWriteAndType as RW

parseModuleHeader :: String -> String
parseModuleHeader text =
  case [RW.trimLine rest | line <- lines text, "module " `RW.prefixOf` RW.trimLine line, let rest = drop 7 (RW.trimLine line)] of
    (name : _) -> takeWhile (\c -> c /= ' ' && c /= '(') name
    _ -> ""

parseBindingsNumbered :: String -> [BindingSpan]
parseBindingsNumbered text = map spanFromChunk (joinSignatureChunks (bindingChunks (lines text)))

bindingChunks :: [String] -> [(Int, Int, [String])]
bindingChunks lines' = go (zip [1 ..] lines') []
  where
    go [] acc = reverse acc
    go indexed@((start, line) : rest) acc
      | isIgnoredDeclaration line = go rest acc
      | RW.isSkippableTopLine line = go rest acc
      | not (RW.isTopLevelLine line) = go rest acc
      | otherwise =
          let (chunk, rest') = takeChunkIndexed indexed
              trimmed = trimTrailingBlankLines chunk
              end = fst (last trimmed)
           in go rest' ((start, end, map snd trimmed) : acc)

takeChunkIndexed :: [(Int, String)] -> ([(Int, String)], [(Int, String)])
takeChunkIndexed [] = ([], [])
takeChunkIndexed ((i, line) : rest) =
  case break isNextBindingStart rest of
    (middle, []) -> ((i, line) : middle, [])
    (middle, next : more) -> ((i, line) : middle, next : more)

isNextBindingStart :: (Int, String) -> Bool
isNextBindingStart (_, line) =
  RW.isTopLevelLine line
    && not (RW.isSkippableTopLine line)
    && not (isIgnoredDeclaration line)

isIgnoredDeclaration :: String -> Bool
isIgnoredDeclaration line =
  let t = RW.trimLine line
   in "module " `RW.prefixOf` t
        || "import " `RW.prefixOf` t
        || t == "where"

trimTrailingBlankLines :: [(Int, String)] -> [(Int, String)]
trimTrailingBlankLines = reverse . dropWhile (null . RW.trimLine . snd) . reverse

joinSignatureChunks :: [(Int, Int, [String])] -> [(Int, Int, [String])]
joinSignatureChunks [] = []
joinSignatureChunks [chunk] = [chunk]
joinSignatureChunks (first : second : rest) =
  case (chunkHead first, chunkHead second) of
    (Just (firstName, SignatureBinding), Just (secondName, FunctionBinding))
      | firstName == secondName -> joinSignatureChunks (joinChunks first second : rest)
    _ -> first : joinSignatureChunks (second : rest)

chunkHead :: (Int, Int, [String]) -> Maybe (String, BindingKind)
chunkHead (_, _, line : _) = bindingHead line
chunkHead _ = Nothing

joinChunks :: (Int, Int, [String]) -> (Int, Int, [String]) -> (Int, Int, [String])
joinChunks (start, _, first) (_, end, second) = (start, end, first ++ second)

spanFromChunk :: (Int, Int, [String]) -> BindingSpan
spanFromChunk (start, end, chunk) =
  let (name, kind) = maybe ("?", OtherBinding) id (bindingHead (head chunk))
   in BindingSpan
        { bindingName = name,
          bindingKind = kind,
          bindingStartLine = start,
          bindingEndLine = end,
          bindingText = unlines chunk
        }

bindingHead :: String -> Maybe (String, BindingKind)
bindingHead line =
  let t = RW.trimLine line
   in if "instance " `RW.prefixOf` t
        then Just ("instance", InstanceBinding)
        else
          case words t of
            "data" : name : _ | validTypeName name -> Just (takeWhile isTypeNameChar name, TypeDataBinding)
            "newtype" : name : _ | validTypeName name -> Just (takeWhile isTypeNameChar name, TypeNewtypeBinding)
            "type" : name : _ | validTypeName name -> Just (takeWhile isTypeNameChar name, TypeSynonymBinding)
            name : "::" : _ | validValueName name -> Just (name, SignatureBinding)
            name : _ | validValueName name -> Just (name, FunctionBinding)
            _ -> Nothing

isTypeNameChar :: Char -> Bool
isTypeNameChar c = isAlphaNum c || c == '_' || c == '\''

validTypeName :: String -> Bool
validTypeName (c : _) = isUpper c
validTypeName _ = False

validValueName :: String -> Bool
validValueName (c : cs) = isAlpha c && all (\x -> isAlphaNum x || x == '_' || x == '\'') cs
validValueName _ = False

lookupBinding :: String -> [BindingSpan] -> Maybe BindingSpan
lookupBinding name spans = findMatch name spans
  where
    findMatch _ [] = Nothing
    findMatch wanted (x : xs)
      | bindingName x == wanted = Just x
      | otherwise = findMatch wanted xs
