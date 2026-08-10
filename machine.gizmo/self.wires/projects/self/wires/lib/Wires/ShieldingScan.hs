-- Installer preflight route: wires.exe --shielding-scan <gizmos-root>
module Wires.ShieldingScan where

import Control.Monad
import Data.List
import System.Directory
import System.FilePath
import Wires.HsParse
import qualified ReadWriteAndType as RW

maxReportedShieldingErrors :: Int
maxReportedShieldingErrors = 10

excludedDirNames :: [String]
excludedDirNames =
  [ "dist-newstyle",
    ".wires-verification",
    ".wires-cabal",
    ".codebase-safety",
    "bin",
    "terminals",
    "mcps",
    ".git",
    "node_modules",
    "inbox",
    "projects_prev",
    "agent-tools"
  ]

checkShieldingScan :: FilePath -> IO String
checkShieldingScan gizmosRoot = do
  report <- shieldingScanReport gizmosRoot
  if null report
    then pure ""
    else errorWithoutStackTrace (unlines ("wires shielding scan fail:" : report))

shieldingScanReport :: FilePath -> IO [String]
shieldingScanReport gizmosRoot = do
  root <- canonicalizePath gizmosRoot
  files <- fmap sort (collectHsFiles root [])
  hits <- mapM (shieldingHits root) files
  let flat = concat hits
  pure (take maxReportedShieldingErrors flat)

shieldingHits :: FilePath -> FilePath -> IO [String]
shieldingHits root path = do
  text <- RW.readFileLatin1 path
  let parsed = parseHsHeader path text
      rel = normalise (makeRelative root path)
  pure [rel ++ ": " ++ err | err <- headerShieldingErrors parsed]

collectHsFiles :: FilePath -> [FilePath] -> IO [FilePath]
collectHsFiles dir relAcc = do
  entries <- listDirectory dir
  foldM (walkEntry dir) relAcc entries

walkEntry :: FilePath -> [FilePath] -> String -> IO [FilePath]
walkEntry dir acc entry =
  let path = dir </> entry
   in do
        isDir <- doesDirectoryExist path
        if isDir
          then
            if entry `elem` excludedDirNames
              then pure acc
              else collectHsFiles path acc
          else
            if takeExtension entry == ".hs"
              then do
                isFile <- doesFileExist path
                pure (if isFile then path : acc else acc)
              else pure acc
