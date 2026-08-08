{-|
Preliminary codebase-safety gate: fingerprint all tracked .hs sources under a
gizmos collection root. The stamp advances only via Elliot land routes (submit /
assist-submit), and installer.bat refuses to compile when the live tree drifts.

Future: lines marked with caveat comments (brace-dash-dash style) may be
excluded from the fingerprint once a subsequent agent implements that parser.
-}
module Wires.CodebaseSafety where

import Control.Exception
import Control.Monad
import Data.List
import System.Directory
import System.FilePath
import System.IO

codebaseSafetyStampFile :: FilePath -> FilePath
codebaseSafetyStampFile gizmosRoot =
  gizmosRoot </> ".codebase-safety" </> "fingerprint.stamp"

computeCodebaseFingerprint :: FilePath -> IO String
computeCodebaseFingerprint gizmosRoot = do
  root <- canonicalizePath gizmosRoot
  files <- fmap sort (codebaseHsFiles root)
  chunks <- mapM (fingerprintChunk root) files
  pure (show (hashText (concat chunks)))

codebaseSafetyStatus :: FilePath -> IO String
codebaseSafetyStatus gizmosRoot = do
  current <- computeCodebaseFingerprint gizmosRoot
  let stampFile = codebaseSafetyStampFile gizmosRoot
  exists <- doesFileExist stampFile
  if not exists
    then
      pure
        ( unlines
            [ "codebase-safety: no stamp",
              "scope: all .hs under gizmos root (preliminary v1)",
              "action: run wires --codebase-safety-advance <gizmos-root> after Elliot lands edits",
              "current: " ++ current
            ]
        )
    else do
      recorded <- readStampLine stampFile
      if recorded == current
        then pure (unlines ["codebase-safety: current", "fingerprint: " ++ current])
        else
          pure
            ( unlines
                [ "codebase-safety: drift",
                  "reason: .hs tree differs from Elliot-advanced stamp",
                  "action: restore sources to match stamp, or land edits via Elliot hs-submit",
                  "recorded: " ++ recorded,
                  "current: " ++ current
                ]
            )

recordCodebaseSafetyStamp :: FilePath -> IO String
recordCodebaseSafetyStamp gizmosRoot = do
  fingerprint <- computeCodebaseFingerprint gizmosRoot
  let stampFile = codebaseSafetyStampFile gizmosRoot
  createDirectoryIfMissing True (takeDirectory stampFile)
  writeFile stampFile (fingerprint ++ "\n")
  pure (unlines ["codebase-safety: stamp recorded", "fingerprint: " ++ fingerprint])

checkCodebaseSafety :: FilePath -> IO String
checkCodebaseSafety gizmosRoot = do
  let stampFile = codebaseSafetyStampFile gizmosRoot
  exists <- doesFileExist stampFile
  current <- computeCodebaseFingerprint gizmosRoot
  if not exists
    then recordCodebaseSafetyStamp gizmosRoot
    else do
      recorded <- readStampLine stampFile
      if recorded == current
        then pure ""
        else
          error
            ( unlines
                [ "codebase-safety: installer blocked",
                  "reason: direct or manual .hs edits detected (stamp not advanced via Elliot)",
                  "action: restore the codebase to the recorded fingerprint, then use Elliot hs-submit",
                  "recorded: " ++ recorded,
                  "current: " ++ current,
                  "note: preliminary gate; future brace-dash-dash caveat comments not yet implemented"
                ]
            )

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
    "node_modules"
  ]

codebaseHsFiles :: FilePath -> IO [FilePath]
codebaseHsFiles root = collectHsFiles root []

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

fingerprintChunk :: FilePath -> FilePath -> IO String
fingerprintChunk root path = do
  text <- readFileLatin1 path
  pure (normalise (makeRelative root path) ++ "\n" ++ text ++ "\n")

readFileLatin1 :: FilePath -> IO String
readFileLatin1 path = do
  h <- openFile path ReadMode
  hSetEncoding h latin1
  hGetContents h

readStampLine :: FilePath -> IO String
readStampLine path = do
  result <- try (withFile path ReadMode hGetLine) :: IO (Either SomeException String)
  pure (either (const "") id result)

hashText :: String -> Integer
hashText = hashFoldl hashStep 2166136261

hashFoldl :: (a -> b -> a) -> a -> [b] -> a
hashFoldl f z xs = case xs of
  [] -> z
  (y : ys) -> hashFoldl f (f z y) ys

hashStep :: Integer -> Char -> Integer
hashStep value char = ((value * 16777619) + toInteger (fromEnum char)) `mod` 1000000007