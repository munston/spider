{-# LANGUAGE ScopedTypeVariables #-}

-- | All-or-rollback publication for recovery executables.
module Spoons.RecoveryTransaction where

import Control.Exception
import Control.Monad
import Data.IORef
import System.Directory
import System.FilePath

data Replacement = Replacement
  { replacementSource :: FilePath,
    replacementTarget :: FilePath
  }
  deriving (Eq, Show)

replaceFiles :: [Replacement] -> IO ()
replaceFiles replacements = do
  forM_ replacements $ \replacement -> do
    present <- doesFileExist (replacementSource replacement)
    unless present (fail ("spoons transaction source is missing: " ++ replacementSource replacement))
  let incoming replacement = replacementTarget replacement ++ ".spoons-incoming"
      previous replacement = replacementTarget replacement ++ ".spoons-previous"
      cleanup replacement = do
        safeRemoveFile (incoming replacement)
        safeRemoveFile (previous replacement)
  mapM_ cleanup replacements
  forM_ replacements $ \replacement -> do
    createDirectoryIfMissing True (takeDirectory (replacementTarget replacement))
    copyFile (replacementSource replacement) (incoming replacement)
  installed <- newIORef []
  let rollbackOne replacement = do
        safeRemoveFile (replacementTarget replacement)
        backupExists <- doesFileExist (previous replacement)
        when backupExists (renameFile (previous replacement) (replacementTarget replacement))
      installOne replacement = do
        targetExists <- doesFileExist (replacementTarget replacement)
        when targetExists (renameFile (replacementTarget replacement) (previous replacement))
        renameFile (incoming replacement) (replacementTarget replacement) `onException` rollbackOne replacement
        modifyIORef' installed (replacement :)
      rollbackInstalled = readIORef installed >>= mapM_ rollbackOne
  mapM_ installOne replacements `onException` (rollbackInstalled >> mapM_ cleanup replacements)
  mapM_ cleanup replacements

replaceDirectoryFromFiles :: FilePath -> [(FilePath, FilePath)] -> IO ()
replaceDirectoryFromFiles destination sources = do
  let incoming = destination ++ ".spoons-incoming"
      previous = destination ++ ".spoons-previous"
  incomingExists <- doesPathExist incoming
  previousExists <- doesPathExist previous
  when (incomingExists || previousExists) $
    fail ("spoons transaction has stale staging beside " ++ destination)
  createDirectoryIfMissing True incoming
  let cleanupIncoming = safeRemoveDirectory incoming
  (do
      forM_ sources $ \(source, name) -> do
        present <- doesFileExist source
        unless present (fail ("spoons snapshot source is missing: " ++ source))
        copyFile source (incoming </> name)
      destinationExists <- doesDirectoryExist destination
      when destinationExists (renameDirectory destination previous)
      onException
        (renameDirectory incoming destination)
        (do
            backupExists <- doesDirectoryExist previous
            when backupExists (renameDirectory previous destination)
        )
      safeRemoveDirectory previous
    ) `onException` cleanupIncoming

safeRemoveFile :: FilePath -> IO ()
safeRemoveFile path = do
  present <- doesFileExist path
  when present (removeFile path)

safeRemoveDirectory :: FilePath -> IO ()
safeRemoveDirectory path = do
  present <- doesDirectoryExist path
  when present (removeDirectoryRecursive path)
