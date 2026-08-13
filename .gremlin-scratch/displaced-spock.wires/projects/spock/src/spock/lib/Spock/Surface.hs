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
    && length (surfaceGoIs target) == length (surfaceGoIs fallback)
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

routeRows :: String -> [String]
routeRows text = mapMaybeQuoted (tails text)
  where
    marker = "routeOption = \""
    mapMaybeQuoted [] = []
    mapMaybeQuoted (value : rest)
      | marker `isPrefixOf` value = takeWhile (/= '"') (drop (length marker) value) : mapMaybeQuoted rest
      | otherwise = mapMaybeQuoted rest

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
