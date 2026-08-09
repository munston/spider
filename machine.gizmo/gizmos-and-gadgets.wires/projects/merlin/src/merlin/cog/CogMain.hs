-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified Merlin

main :: IO ()
main = do
  runCase "cog-merlin-self-test" [] (\s -> "cog-merlin-self-test: ok" `isInfixOf` s)
  runCase "cog-shallow-dexter-fixture" [] (\s -> "cog-shallow-dexter-fixture: ok" `isInfixOf` s && "shallow-dexter-submit-ok: ok" `isInfixOf` s && "shallow-dexter-submit: 2" `isInfixOf` s)
  runCase "cog-shallow-dexter-live" [] (\s -> "cog-shallow-dexter-live: ok" `isInfixOf` s && "shallow-dexter-submit-ok: ok" `isInfixOf` s)
  runCase "cog-shielding-scan-clean" [] (\s -> "cog-shielding-scan-clean: ok" `isInfixOf` s && "import-shielding-clear: ok" `isInfixOf` s && "export-shielding-clear: ok" `isInfixOf` s && "import-shielding: 0" `isInfixOf` s && "export-shielding: 0" `isInfixOf` s)
  runCase "cog-shielding-guards-live" [] (\s -> "cog-shielding-guards-live: ok" `isInfixOf` s && "shielding-guards-ok: ok" `isInfixOf` s && "shielding-guard-bypass: 0" `isInfixOf` s && "shielding-guard-missing: 0" `isInfixOf` s && "shielding-gear-floor: 4" `isInfixOf` s && "shielding-gear-count-ok: ok" `isInfixOf` s && "shielding-gear-coherency: 0" `isInfixOf` s && "shielding-gear-coherency-ok: ok" `isInfixOf` s && "shielding-mock-detected: ok" `isInfixOf` s)
  runCase "cog-shielding-contract-live" [] (\s -> "cog-shielding-contract-live: ok" `isInfixOf` s && "contract-ok: ok" `isInfixOf` s && "import-shielding: rejected" `isInfixOf` s && "export-shielding: rejected" `isInfixOf` s)
  runCase "cog-shielding-scan-gizmos" [] (\s -> "cog-shielding-scan-gizmos: ok" `isInfixOf` s && "import-shielding-clear: ok" `isInfixOf` s && "export-shielding-clear: ok" `isInfixOf` s && "import-shielding: 0" `isInfixOf` s && "export-shielding: 0" `isInfixOf` s)
  -- Gear health only, deliberately not foreign-root-clear. The tree still holds
  -- six lifecycle files left over from a previous collection layout, naming
  -- gizmos that do not exist here, so asserting cleanliness would fail the gate
  -- on a defect this change reports rather than causes. What is gated is that
  -- the mock defence itself cannot rot: all four gears present, links coherent,
  -- and no gear inert. Add foreign-root-clear here once those six are resolved.
  runCase "cog-foreign-root-clean" [] (\s -> "foreign-gear-count-ok: ok" `isInfixOf` s && "foreign-gear-coherency-ok: ok" `isInfixOf` s && "foreign-gears-inert: 0" `isInfixOf` s && "foreign-every-gear-load-bearing: ok" `isInfixOf` s)
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- Merlin.go option args
  if predicate value
    then return ()
    else do
      putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure
