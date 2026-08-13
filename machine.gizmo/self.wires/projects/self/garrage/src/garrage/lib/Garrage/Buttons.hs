module Garrage.Buttons where

import System.FilePath
import System.Directory
import qualified ReadWriteAndType as RW
import qualified Buttons as ButtonRecord

writeButton :: FilePath -> FilePath -> String -> [String] -> IO ()
writeButton dir fileName endpoint arguments =
  case ButtonRecord.renderButtonRecord endpoint arguments of
    Left message -> ioError (userError message)
    Right body -> writeGeneratedFile (dir </> fileName) (body ++ "\n")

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
