module Cloudflare.Placeholder where

import System.Directory
import System.FilePath
import ReadWriteAndType.CommandProcessor
import Data.Char
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd

writeIndexWithMarker :: FilePath -> String -> IO ()
writeIndexWithMarker deployDir marker = do
  createDirectoryIfMissing True deployDir
  let html = unlines
        [ "<!doctype html>"
        , "<html><head><meta charset=\"utf-8\"><title>llambda deployment cog</title></head>"
        , "<body>"
        , "<h1>llambda deployment cog</h1>"
        , "<main id=\"llambda-cog-marker\">" ++ escapeHtml marker ++ "</main>"
        , "</body></html>"
        ]
  RW.writeFileTextAs (deployDir </> "index.html") html

-- Generate a simple index.html with a fresh token and write it into the deploy directory.
-- Returns the generated token.
writePlaceholderIndex :: FilePath -> IO String
writePlaceholderIndex deployDir = do
  raw <- Cmd.readProcess "cmd" ["/c", "echo %RANDOM%-%DATE%-%TIME%"] ""
  let token = filter (\r -> isAlphaNum r || r == '-') raw
  writeIndexWithMarker deployDir token
  pure token

escapeHtml :: String -> String
escapeHtml =
  concatMap escapeChar

escapeChar :: Char -> String
escapeChar char =
  case char of
    '<' -> "&lt;"
    '>' -> "&gt;"
    '&' -> "&amp;"
    '"' -> "&quot;"
    '\'' -> "&#39;"
    _ -> [char]
