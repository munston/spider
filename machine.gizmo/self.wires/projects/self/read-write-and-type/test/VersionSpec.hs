{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import Control.Exception
import Control.Monad
import qualified ReadWriteAndType as RW
import ReadWriteAndType.Transaction
import ReadWriteAndType.Version
import System.Directory
import System.Exit
import System.FilePath

main :: IO ()
main = do
  duplicateNamesAreRejected
  bumpAndStampMovesTogether
  failedReplacementRollsBack
  putStrLn "read-write-and-type version contract passed"

duplicateNamesAreRejected :: IO ()
duplicateNamesAreRejected =
  case parseVersionConfig "connector: 1.0.0\nconnector: 2.0.0\n" of
    Left _ -> pure ()
    Right _ -> failTest "duplicate version names were accepted"

bumpAndStampMovesTogether :: IO ()
bumpAndStampMovesTogether = RW.withTempDirectory "rwat-version-" $ \root -> do
  let config = root </> "versions.config"
      cabal = root </> "sample.cabal"
  RW.writeFileTextAs config "connector: 1.2.3.0\n"
  RW.writeFileTextAs cabal "name: sample\nversion: 1.2.3.0\nbuild-type: Simple\n"
  next <- bumpAndStampCabal config "connector" cabal
  configAfter <- RW.readFileStrict config
  cabalAfter <- RW.readFileStrict cabal
  assert (next == Version 1 2 4 0) "unexpected release version"
  assert ("connector: 1.2.4.0" `contains` configAfter) "config was not bumped"
  assert ("version: 1.2.4.0" `contains` cabalAfter) "Cabal package was not stamped"

failedReplacementRollsBack :: IO ()
failedReplacementRollsBack = RW.withTempDirectory "rwat-rollback-" $ \root -> do
  let first = root </> "first.txt"
      impossible = root </> "directory-target"
  RW.writeFileTextAs first "before\n"
  createDirectory impossible
  outcome <- try (replaceTextFiles [(first, "after\n"), (impossible, "cannot replace a directory\n")]) :: IO (Either SomeException ())
  after <- RW.readFileStrict first
  assert (either (const True) (const False) outcome) "replacement fixture unexpectedly succeeded"
  assert (after == "before\n") "first output was not rolled back after the second failed"

contains :: String -> String -> Bool
contains needle value = any (prefix needle) (tails value)
  where
    tails [] = [[]]
    tails text@(_ : rest) = text : tails rest
    prefix [] _ = True
    prefix _ [] = False
    prefix (a : as) (b : bs) = a == b && prefix as bs

assert :: Bool -> String -> IO ()
assert condition message = unless condition (failTest message)

failTest :: String -> IO a
failTest message = putStrLn ("RWAT version contract failed: " ++ message) >> exitFailure
