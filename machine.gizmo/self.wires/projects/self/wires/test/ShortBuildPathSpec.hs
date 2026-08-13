module Main where

import Control.Monad
import Data.List
import System.Directory
import System.FilePath
import qualified Wires.ShortBuildPath as ShortBuildPath

main :: IO ()
main = do
  workDir <- makeAbsolute "."
  buildDir <- ShortBuildPath.shortBuildDirFor workDir
  assert "build root is outside the source tree" (not (normaliseCase workDir `isPrefixOf` normaliseCase buildDir))
  assert "default build root uses the central .builds store" (".builds" `elem` splitDirectories buildDir)
  assert "default build root remains short on Windows" (length buildDir < 120)
  (preparedDir, preparedArgs) <- ShortBuildPath.prepareCabalArgs workDir ["build", "wires"]
  assert "prepared build root matches the calculated root" (normalise preparedDir == normalise buildDir)
  assert "default builddir is passed to Cabal" (("--builddir=" ++ buildDir) `elem` preparedArgs)
  exists <- doesDirectoryExist buildDir
  assert "preparing Cabal creates the build root" exists
  let explicit = workDir </> "explicit-build"
  (explicitDir, explicitArgs) <- ShortBuildPath.prepareCabalArgs workDir ["build", "--builddir", explicit]
  assert "an explicit builddir remains authoritative" (normalise explicitDir == normalise explicit)
  assert "an explicit builddir is not duplicated" (length (filter (isPrefixOf "--builddir") explicitArgs) == 1)
  putStrLn ("short build path contract passed: " ++ buildDir)

assert :: String -> Bool -> IO ()
assert label condition = unless condition (error ("assertion failed: " ++ label))

normaliseCase :: FilePath -> FilePath
normaliseCase = map lowerAscii . normalise
  where
    lowerAscii c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c
