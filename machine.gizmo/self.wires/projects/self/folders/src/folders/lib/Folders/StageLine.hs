module Folders.StageLine where

import System.FilePath

-- | One token-efficient line: @tool k1=v1 k2=v2@.
stageLine :: String -> [(String, String)] -> String
stageLine tool pairs =
  unwords (tool : [key ++ "=" ++ value | (key, value) <- pairs])

stageKey :: FilePath -> String
stageKey = takeWhile (/= '.') . takeFileName . takeBaseName