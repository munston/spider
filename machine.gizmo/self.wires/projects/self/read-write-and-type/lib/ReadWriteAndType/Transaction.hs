{-# LANGUAGE ScopedTypeVariables #-}

-- | All-or-rollback replacement of a related set of text files.
module ReadWriteAndType.Transaction where

import Control.Exception
import Control.Monad
import Data.IORef
import Data.List
import qualified ReadWriteAndType as RW
import System.Directory
import System.FilePath
import System.IO

data Prepared = Prepared
  { preparedTarget :: FilePath,
    preparedIncoming :: FilePath,
    preparedPrevious :: FilePath,
    preparedHadTarget :: Bool
  }

replaceTextFiles :: [(FilePath, String)] -> IO ()
replaceTextFiles outputs = do
  let targets = map fst outputs
  unless (length targets == length (nub targets)) (fail "RWAT transaction repeats an output path")
  prepared <- prepareAll outputs
  installed <- newIORef []
  let rollbackOne item = do
        targetPresent <- doesFileExist (preparedTarget item)
        when targetPresent (removeFile (preparedTarget item))
        previousPresent <- doesFileExist (preparedPrevious item)
        when previousPresent (renameFile (preparedPrevious item) (preparedTarget item))
      cleanup item = do
        removeIfPresent (preparedIncoming item)
        removeIfPresent (preparedPrevious item)
      installOne item = do
        when (preparedHadTarget item) (renameFile (preparedTarget item) (preparedPrevious item))
        renameFile (preparedIncoming item) (preparedTarget item) `onException` rollbackOne item
        modifyIORef' installed (item :)
      rollbackInstalled = readIORef installed >>= mapM_ rollbackOne
  mapM_ installOne prepared `onException` (rollbackInstalled >> mapM_ cleanup prepared)
  mapM_ cleanup prepared

prepareAll :: [(FilePath, String)] -> IO [Prepared]
prepareAll = go []
  where
    go prepared [] = pure (reverse prepared)
    go prepared ((target, body) : rest) = do
      createDirectoryIfMissing True (takeDirectory target)
      (incoming, handle) <- openTempFile (takeDirectory target) ".rwat-incoming"
      hClose handle
      let previous = incoming ++ ".previous"
      hadTarget <- doesFileExist target
      let item = Prepared target incoming previous hadTarget
      newline <-
        if hadTarget
          then RW.fileTextNewline <$> RW.readFileText target
          else pure (RW.newlineForPath target)
      let staged = RW.FileText {RW.fileTextPath = incoming, RW.fileTextNewline = newline, RW.fileTextBody = RW.normalizeToLf body}
      (RW.writeFileText staged >> go (item : prepared) rest)
        `onException` mapM_ cleanupPrepared (item : prepared)

cleanupPrepared :: Prepared -> IO ()
cleanupPrepared item = do
  removeIfPresent (preparedIncoming item)
  removeIfPresent (preparedPrevious item)

removeIfPresent :: FilePath -> IO ()
removeIfPresent path = do
  present <- doesFileExist path
  when present (removeFile path)
