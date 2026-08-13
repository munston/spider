module Spock.Surface where

import Data.Char
import Data.List
import Spock.Model
import System.Directory
import System.FilePath

inspectSurface :: FilePath -> IO RouteSurface
inspectSurface wires = do
  files <- collectFiles wires
  nuts <- mapM readFile [path | path <- files, takeFileName path == "package.nut"]
  sources <- mapM readFile [path | path <- files, takeExtension path == ".hs", "lib" `elem` splitDirectories path]
  pure
    RouteSurface
      { surfaceGoIs = sort . nub $ concatMap goIsRows nuts,
        surfaceCogRoutes = sort . nub $ concatMap routeRows sources
      }

sameSurface :: RouteSurface -> RouteSurface -> Bool
sameSurface target fallback =
  not (null (surfaceGoIs target))
    && not (null (surfaceCogRoutes target))
    && surfaceGoIs target == surfaceGoIs fallback
    && surfaceCogRoutes target == surfaceCogRoutes fallback

renderSurface :: RouteSurface -> String
renderSurface surface =
  unlines
    [ "go-is-count: " ++ show (length (surfaceGoIs surface)),
      "cog-route-count: " ++ show (length (surfaceCogRoutes surface)),
      "cog-routes: " ++ unwords (surfaceCogRoutes surface)
    ]

goIsRows :: String -> [String]
goIsRows text =
  [ trim (drop (length "go-is:") row)
    | row <- lines text,
      "go-is:" `isPrefixOf` trim row
  ]

-- | Read route declarations as Haskell tokens rather than one exact formatting
-- string.  Wires and formatters are free to place whitespace or line breaks
-- around the equals sign.  Comments and string contents must not manufacture a
-- route that is absent from the implementation.
routeRows :: String -> [String]
routeRows = collect . lexRouteSurface
  where
    collect (Identifier "routeOption" : Equals : Quoted value : rest) = value : collect rest
    collect (_ : rest) = collect rest
    collect [] = []

data RouteLexeme = Identifier String | Equals | Quoted String
  deriving (Eq, Show)

lexRouteSurface :: String -> [RouteLexeme]
lexRouteSurface [] = []
lexRouteSurface ('-' : '-' : rest) = lexRouteSurface (dropLine rest)
lexRouteSurface ('{' : '-' : rest) = lexRouteSurface (dropBlock 1 rest)
lexRouteSurface ('"' : rest) =
  let (value, remaining) = quoted rest
   in Quoted value : lexRouteSurface remaining
lexRouteSurface ('=' : rest) = Equals : lexRouteSurface rest
lexRouteSurface value@(character : rest)
  | isAlpha character || character == '_' =
      let (name, remaining) = span (\item -> isAlphaNum item || item `elem` ("_'" :: String)) value
       in Identifier name : lexRouteSurface remaining
  | otherwise = lexRouteSurface rest

quoted :: String -> (String, String)
quoted = go []
  where
    go acc [] = (reverse acc, [])
    go acc ('\\' : escaped : rest) = go (escaped : '\\' : acc) rest
    go acc ('"' : rest) = (reverse acc, rest)
    go acc (character : rest) = go (character : acc) rest

dropLine :: String -> String
dropLine value =
  case dropWhile (/= '\n') value of
    [] -> []
    _ : rest -> rest

dropBlock :: Int -> String -> String
dropBlock _ [] = []
dropBlock depth ('{' : '-' : rest) = dropBlock (depth + 1) rest
dropBlock depth ('-' : '}' : rest)
  | depth <= 1 = rest
  | otherwise = dropBlock (depth - 1) rest
dropBlock depth (_ : rest) = dropBlock depth rest

collectFiles :: FilePath -> IO [FilePath]
collectFiles root = do
  entries <- listDirectory root
  concat <$> mapM visit [root </> entry | entry <- entries, not (ignored entry)]
  where
    visit path = do
      directory <- doesDirectoryExist path
      if directory then collectFiles path else pure [path]
    ignored name = name `elem` ["dist-newstyle", "bin", ".git", ".build", ".install", ".test"]

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
