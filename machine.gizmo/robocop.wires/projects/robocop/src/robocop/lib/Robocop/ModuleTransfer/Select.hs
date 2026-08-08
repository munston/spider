module Robocop.ModuleTransfer.Select where

import Robocop.ModuleTransfer.Parse
import Robocop.ModuleTransfer.Types

data Selector
  = BySymbol String
  | ByLineRange Int Int
  deriving (Eq, Show)

parseSelector :: String -> Either String Selector
parseSelector raw =
  let t = trimSelector raw
   in if null t
        then Left "module-transfer: empty selector"
        else
          case parseLineRangeToken t of
            Just (start, end) -> Right (ByLineRange start end)
            Nothing -> Right (BySymbol t)

trimSelector :: String -> String
trimSelector = dropWhile (== ' ') . reverse . dropWhile (== ' ') . reverse

parseLineRangeToken :: String -> Maybe (Int, Int)
parseLineRangeToken token =
  let stripped =
        case token of
          '@' : rest -> rest
          _ -> token
      body =
        case break (== ':') stripped of
          ("lines", ':' : rest) -> rest
          _ -> stripped
   in case break (== '-') body of
        (startRaw, '-' : endRaw) ->
          case (readInt startRaw, readInt endRaw) of
            (Just start, Just end) | start > 0, end >= start -> Just (start, end)
            _ -> Nothing
        _ -> Nothing
  where
    readInt s =
      case reads (trimSelector s) of
        [(n, "")] -> Just n
        _ -> Nothing

resolveSelectors :: String -> [String] -> Either String [BindingSpan]
resolveSelectors sourceText selectors =
  go selectors []
  where
    go [] acc = Right (reverse acc)
    go (raw : rest) acc =
      case parseSelector raw of
        Left err -> Left err
        Right (BySymbol symbol) ->
          case lookupBinding symbol (parseBindingsNumbered sourceText) of
            Nothing -> Left ("module-transfer: unknown symbol: " ++ symbol)
            Just binding -> go rest (binding : acc)
        Right (ByLineRange start end) ->
          case lineRangeBinding sourceText start end of
            Left err -> Left err
            Right binding -> go rest (binding : acc)

lineRangeBinding :: String -> Int -> Int -> Either String BindingSpan
lineRangeBinding text start end =
  let ls = lines text
      total = length ls
   in if start < 1 || end < start
        then Left ("module-transfer: invalid line range: " ++ show start ++ "-" ++ show end)
        else if end > total
          then Left ("module-transfer: line range past end of file (" ++ show total ++ " lines)")
          else
            Right
              BindingSpan
                { bindingName = "lines:" ++ show start ++ "-" ++ show end,
                  bindingKind = OtherBinding,
                  bindingStartLine = start,
                  bindingEndLine = end,
                  bindingText = unlines (take (end - start + 1) (drop (start - 1) ls))
                }

bindingsInRange :: String -> Int -> Int -> [BindingSpan]
bindingsInRange text start end =
  filter
    (\b -> bindingStartLine b >= start && bindingStartLine b <= end)
    (parseBindingsNumbered text)

selectorLabel :: Selector -> String
selectorLabel (BySymbol s) = s
selectorLabel (ByLineRange start end) = "lines:" ++ show start ++ "-" ++ show end