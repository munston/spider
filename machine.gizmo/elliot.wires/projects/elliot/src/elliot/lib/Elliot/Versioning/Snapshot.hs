{-|
Module: Elliot.Versioning.Snapshot

Purpose:
	Content fingerprints for versionable objects.

	A version is only meaningful against the content it was cut from, so every
	record carries the fingerprint of its object at the moment it was published.
	Deviation is then decided by recomputing and comparing, never by timestamps:
	the landers copy whole trees and rewrite every mtime, so modification times
	say nothing about whether content changed.

	The hash matches the one garrage uses for its verification stamps, so the
	two layers agree on what "changed" means.
-}
module Elliot.Versioning.Snapshot where

import Control.Monad
import Data.List
import System.Directory
import System.FilePath

-- | Directories that never contribute to a fingerprint: build state, vendored
-- binaries, generated lifecycle, and the manifest itself.
ignoredSnapshotEntry :: FilePath -> Bool
ignoredSnapshotEntry entry =
  entry
    `elem` [ "dist-newstyle",
             "bin",
             ".buttons",
             ".build",
             ".install",
             ".test",
             ".document",
             ".wires-verification",
             ".wires-cabal",
             ".git"
           ]

isManifestFile :: FilePath -> Bool
isManifestFile path = takeExtension path == ".versions"

snapshotFiles :: FilePath -> IO [FilePath]
snapshotFiles root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else do
      entries <- listDirectory root
      fmap concat $
        forM (sort entries) $ \entry ->
          if ignoredSnapshotEntry entry
            then pure []
            else do
              let path = root </> entry
              isDir <- doesDirectoryExist path
              isFile <- doesFileExist path
              if isDir
                then snapshotFiles path
                else pure [path | isFile, not (isManifestFile path)]

-- | Fingerprint of everything under a root that counts as content.
snapshotFingerprint :: FilePath -> IO String
snapshotFingerprint root = do
  files <- snapshotFiles root
  chunks <- mapM (snapshotChunk root) files
  pure (show (hashText (concat chunks)))

snapshotChunk :: FilePath -> FilePath -> IO String
snapshotChunk root path = do
  text <- readFileStrict path
  pure (normalise (makeRelative root path) ++ "\n" ++ text ++ "\n")

readFileStrict :: FilePath -> IO String
readFileStrict path = do
  text <- readFile path
  length text `seq` pure text

hashText :: String -> Integer
hashText = foldl' hashStep 2166136261

hashStep :: Integer -> Char -> Integer
hashStep value char =
  ((value * 16777619) + toInteger (fromEnum char)) `mod` 1000000007
