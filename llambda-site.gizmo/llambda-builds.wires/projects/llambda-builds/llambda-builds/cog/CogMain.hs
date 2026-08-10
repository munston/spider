-- | Cog harness for llambda-builds examination routes.
--
-- Invokes the library go-is directly so cogs exercise real inventory, gear,
-- artefact, and ship-input checks rather than a stub executable.
module Main where

import Data.List
import LlambdaBuilds
import System.Exit
import qualified ReadWriteAndType as RW

main :: IO ()
main = do
  mapM_ runVerified verifiedRoutes
  RW.putStrLn "llambda-builds-cog: ok"

runVerified :: VerifiedRoute -> IO ()
runVerified route = do
  value <- go (routeOption route) (routeArgs route)
  let ok = all (`isInfixOf` value) (requiredSnippets (routeOption route))
  if ok
    then RW.putStrLn ("cog pass: " ++ routeOption route)
    else do
      RW.putStrLn ("cog failed for " ++ routeOption route ++ ":")
      RW.putStrLn value
      exitFailure

requiredSnippets :: String -> [String]
requiredSnippets "--list" = ["ship-site", "cog-exam-inventory"]
requiredSnippets "cog-exam-inventory" = ["cog-exam-inventory: ok", "decision-count:"]
requiredSnippets "cog-exam-site-gears" =
  [ "cog-exam-site-gears: ok",
    "site-gear-count-ok: ok",
    "site-gear-coherency-ok: ok",
    "site-mock-detected: ok",
    "site-gears-inert: 0",
    "site-every-gear-load-bearing: ok"
  ]
requiredSnippets "cog-exam-artefacts" = ["cog-exam-artefacts: ok", "artefacts-missing: 0"]
requiredSnippets "cog-exam-ship-inputs" = ["cog-exam-ship-inputs: ok", "ship-inputs-ok: ok"]
requiredSnippets _ = []
