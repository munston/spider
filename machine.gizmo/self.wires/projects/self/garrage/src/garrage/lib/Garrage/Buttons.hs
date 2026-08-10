module Garrage.Buttons where

import System.FilePath
import System.Directory
import qualified ReadWriteAndType as RW

writeButton :: FilePath -> FilePath -> String -> String -> IO ()
writeButton dir fileName endpoint argument =
  writeGeneratedFile (dir </> fileName) (show (endpoint, argument) ++ "\n")

writeButtons :: FilePath -> [FilePath] -> IO ()
writeButtons path entries =
  writeGeneratedFile path (unlines entries)

writeGeneratedFile :: FilePath -> String -> IO ()
writeGeneratedFile path body = do
  createDirectoryIfMissing True (takeDirectory path)
  exists <- doesFileExist path
  if exists
    then do
      current <- RW.readFileStrict path
      if current == body
        then return ()
        else RW.writeFileTextAs path body
    else RW.writeFileTextAs path body

