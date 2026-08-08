-- | Robocop package runtime helpers and test routes.
--
-- This module exposes small command routes consumed by the cog test
-- harness. The primary entrypoint for the package runtime is the
-- `go` dispatcher which accepts string options and arguments and
-- returns a textual result used by the cog to assert correctness.
--
-- The module intentionally keeps its surface small so tests can call
-- into the binary using simple string values rather than a richer API.
module Robocop where

import Folders.Routes
import qualified RobocopySnapshot as RS
import qualified RobocopCompat as RC
import Robocop.ReadWriteAndType (fileTextBody, readFileText)
import System.Directory
import System.FilePath
import Data.List

-- | A local build marker embedded in the source.
--
-- Changing this string updates the package thumbprint which is
-- convenient during iterative verification runs to force a rebuild
-- of the package inside the canonical `install.bat` flow.
robocopBuildMarker :: String
robocopBuildMarker = "build-marker-2026-05-20"

-- | Routes exposed to the wires verification harness with precog
-- predicates. Each entry is used by the generator to record the
-- expected behaviour for quick verification runs.
verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute { routeOption = "--robocop", routeArgs = [], routePrecog = "\\s -> s == \"hello robocop!\"" }
  ]

-- | Route opt-outs (none for this package).
routeOptouts :: [RouteOptout]
routeOptouts =
  []

-- | Dispatch string-based command options used by the package
-- executable. The `go` function is intentionally simple to make it
-- easy to exercise from the cog runner which shell-invokes the built
-- executable and inspects the textual stdout result.
--
-- Supported options:
--
-- * @--robocop@: a sanity-check route returning the constant string
--   @"hello robocop!"@.
-- * @--robocopy-run src dst@: perform duplication of @src@ ÔåÆ @dst@ and
--   return a short status string (success/failure).
-- * @--robocopy-verify-hello src dst@: refresh @dst@, duplicate
--   @src@ ÔåÆ @dst@, verify that @dst/lib/HelloWorld.hs@ contains the
--   expected greeting @"hello <name>!"@ (where @<name>@ is the last
--   underscore-separated token of @dst@), return that greeting on
--   success or a failure string otherwise. The route removes @dst@ on
--   success or failure so the workspace is left clean by default.
go :: String -> [String] -> IO String
go "--robocop" [] = pure "hello robocop!"
go "--robocop" _ = pure "robocop expects no arguments"

-- Simple duplication run: performs the copy and returns a compact status.
go "--robocopy-run" [src,dst] = do
  res <- RC.duplicateProjectWithReplace src dst
  case res of
    RS.RobocopySuccess code _out -> pure ("robocopy:success:" ++ show code)
    RS.RobocopyFailure code _out err -> pure ("robocopy:failure:" ++ show code ++ ":" ++ err)

-- Duplication + verification: copy project, verify greeting text, and
-- clean up the destination. Returns the expected greeting string on
-- success (e.g. "hello alice!").
go "--robocopy-verify-hello" [src,dst] = do
  -- Ensure destination is clean before copying (refresh) and remove it after verification.
  dstExists <- doesDirectoryExist dst
  if dstExists
    then RC.removeIfExists dst
    else return ()
  res <- RC.duplicateProjectWithReplace src dst
  case res of
    RS.RobocopyFailure code _out err -> pure ("robocopy:failure:" ++ show code ++ ":" ++ err)
    RS.RobocopySuccess _code _ -> do
      let base = takeFileName (normalise dst)
          newBase = last (splitOnChar '_' base)
          helloFile = dst </> "lib" </> "HelloWorld.hs"
          expected = "hello " ++ newBase ++ "!"
      exists <- doesFileExist helloFile
      if not exists
        then do
          RC.removeIfExists dst
          pure ("robocopy:verification-failed:missing-file:" ++ helloFile)
        else do
          content <- fileTextBody <$> readFileText helloFile
          if expected `isInfixOf` content
            then do
              RC.removeIfExists dst
              pure expected
            else do
              RC.removeIfExists dst
              pure ("robocopy:verification-failed:expected:" ++ expected)

go option _ = pure ("unknown robocop option: " ++ option)

splitOnChar :: Char -> String -> [String]
splitOnChar _ "" = [""]
splitOnChar c s = case break (== c) s of
  (l, []) -> [l]
  (l, _ : r) -> l : splitOnChar c r
