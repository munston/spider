-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified Merlin
import qualified ReadWriteAndType as RW

main :: IO ()
main = do
  runCase "cog-merlin-self-test" [] (\s -> "cog-merlin-self-test: ok" `isInfixOf` s)
  runCase "cog-shallow-dexter-fixture" [] (\s -> "cog-shallow-dexter-fixture: ok" `isInfixOf` s && "shallow-dexter-submit-ok: ok" `isInfixOf` s && "shallow-dexter-submit: 2" `isInfixOf` s)
  runCase "cog-shallow-dexter-live" [] (\s -> "cog-shallow-dexter-live: ok" `isInfixOf` s && "shallow-dexter-submit-ok: ok" `isInfixOf` s)
  runCase "cog-shielding-scan-clean" [] (\s -> "cog-shielding-scan-clean: ok" `isInfixOf` s && "import-shielding-clear: ok" `isInfixOf` s && "export-shielding-clear: ok" `isInfixOf` s && "import-shielding: 0" `isInfixOf` s && "export-shielding: 0" `isInfixOf` s)
  runCase "cog-shielding-guards-live" [] (\s -> "cog-shielding-guards-live: ok" `isInfixOf` s && "shielding-guards-ok: ok" `isInfixOf` s && "shielding-guard-bypass: 0" `isInfixOf` s && "shielding-guard-missing: 0" `isInfixOf` s && "shielding-gear-floor: 4" `isInfixOf` s && "shielding-gear-count-ok: ok" `isInfixOf` s && "shielding-gear-coherency: 0" `isInfixOf` s && "shielding-gear-coherency-ok: ok" `isInfixOf` s && "shielding-mock-detected: ok" `isInfixOf` s)
  runCase "cog-shielding-contract-live" [] (\s -> "cog-shielding-contract-live: ok" `isInfixOf` s && "contract-ok: ok" `isInfixOf` s && "import-shielding: rejected" `isInfixOf` s && "export-shielding: rejected" `isInfixOf` s)
  runCase "cog-shielding-scan-gizmos" [] (\s -> "cog-shielding-scan-gizmos: ok" `isInfixOf` s && "import-shielding-clear: ok" `isInfixOf` s && "export-shielding-clear: ok" `isInfixOf` s && "import-shielding: 0" `isInfixOf` s && "export-shielding: 0" `isInfixOf` s)
  -- Gated on both halves. foreign-root-clear asserts no tracked lifecycle file
  -- names another collection or a scratchpad, which is the decision itself; the
  -- gear tags assert the mock defence behind it cannot rot, since a check whose
  -- gears went inert would keep passing while proving nothing.
  runCase "cog-foreign-root-clean" [] (\s -> "cog-foreign-root-clean: ok" `isInfixOf` s && "foreign-root: 0" `isInfixOf` s && "foreign-root-scratchpad: 0" `isInfixOf` s && "foreign-root-clear: ok" `isInfixOf` s && "committed-foreign-root: 0" `isInfixOf` s && "committed-root-clear: ok" `isInfixOf` s && "foreign-gear-count-ok: ok" `isInfixOf` s && "foreign-gear-coherency-ok: ok" `isInfixOf` s && "foreign-gears-inert: 0" `isInfixOf` s && "foreign-every-gear-load-bearing: ok" `isInfixOf` s)
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- Merlin.go option args
  if predicate value
    then return ()
    else do
      RW.putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure
