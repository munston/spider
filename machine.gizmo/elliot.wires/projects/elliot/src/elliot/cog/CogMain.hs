-- generated-by: gofur codegen 0.1
module Main where

import Data.List
import System.Exit
import qualified Elliot

main :: IO ()
main = do
  runCase "cog-descriptor-edits" [] (\s -> "cog-descriptor-edits: ok" `isInfixOf` s)
  runCase "--list" [] (\s -> "--list" `isInfixOf` s)
  runCase "config" [] (\s -> "config" `isInfixOf` s)
  runCase "check" [] (\s -> "check" `isInfixOf` s)
  runCase "clean" [] (\s -> "cleaned" `isInfixOf` s)
  runCase "install" [] (\s -> "installed" `isInfixOf` s)
  runCase "surface" [] (\s -> "surface" `isInfixOf` s)
  runCase "resolve" ["program"] (\s -> "resolve" `isInfixOf` s)
  runCase "wires" ["args"] (\s -> "wires" `isInfixOf` s)
  runCase "forks" ["repo","args"] (\s -> "forks" `isInfixOf` s)
  runCase "submit" ["json-file","repo"] (\s -> "submit" `isInfixOf` s)
  runCase "assist-submit" ["json-file","repo"] (\s -> "assist-submit: ok" `isInfixOf` s)
  runCase "github-push" ["repo"] (\s -> "github-push: ok" `isInfixOf` s)
  runCase "github-pull" ["repo"] (\s -> "github-pull: ok" `isInfixOf` s)
  runCase "amalgamate" ["repo"] (\s -> "amalgamate" `isInfixOf` s)
  runCase "accept-epoch" ["repo"] (\s -> "accept-epoch" `isInfixOf` s)
  runCase "promote" ["repo"] (\s -> "promote" `isInfixOf` s)
  runCase "create-agent-gizmo" ["gizmo","engine"] (\s -> "create-agent-gizmo" `isInfixOf` s)
  runCase "delete-gizmo-path" ["path"] (\s -> "delete-gizmo-path" `isInfixOf` s)
  runCase "check-gizmo-isolated" ["ring.gizmo"] (\s -> "gizmo not isolated" `isInfixOf` s)
  runCase "collections" [] (\s -> "collection" `isInfixOf` s)
  runCase "module-transfer-plan" ["lib/Elliot/HsText.hs","Elliot.ModuleTransfer.Sample","trimBlock"] (\s -> "LS_MODULE_TRANSFER_V1" `isInfixOf` s && "symbol: trimBlock" `isInfixOf` s)
  runCase "read-hs" ["lib/Elliot/HsText.hs"] (\s -> "read-hs:" `isInfixOf` s && "trimBlock" `isInfixOf` s)
  runCase "grep-hs" ["trimBlock","lib"] (\s -> "grep-hs:" `isInfixOf` s)
  runCase "read-project" ["package.nut"] (\s -> "read-project:" `isInfixOf` s && "depends:" `isInfixOf` s)
  runCase "grep-project" ["depends","."] (\s -> "grep-project:" `isInfixOf` s)
  runCase "hs-diff" ["lib/Elliot/HsText.hs","cog/fixtures/file-edit/proposed.hs"] (\s -> "LS_HS_FILE_DIFF_V1" `isInfixOf` s)
  runCase "hs-patch" ["lib/Elliot/HsText.hs","cog/fixtures/file-edit/proposed.hs"] (\s -> "LS_FORK_JSON_PATCH_V1" `isInfixOf` s && "LS_HS_FILE_EDIT_V1" `isInfixOf` s)
  runCase "cog-module-transfer-line-endings" [] (\s -> "cog-module-transfer-line-endings: ok" `isInfixOf` s)
  runCase "cog-module-transfer-bindings" [] (\s -> "cog-module-transfer-bindings: ok" `isInfixOf` s)
  runCase "cog-package-module-creation" [] (\s -> "cog-package-module-creation: ok" `isInfixOf` s)
  runCase "cog-bootstrap-tiers" [] (\s -> "cog-bootstrap-tiers: ok" `isInfixOf` s)
  runCase "cog-version-manifest" [] (\s -> "cog-version-manifest: ok" `isInfixOf` s)
  runCase "shielding-contract" [] (\s -> "elliot-shielding-contract: ok" `isInfixOf` s && "import-shielding: rejected" `isInfixOf` s && "export-shielding: rejected" `isInfixOf` s && "open-import: accepted" `isInfixOf` s)
  runCase "shielding-reject" [] (\s -> "elliot-shielding-reject: ok" `isInfixOf` s && "import-shielding: ok" `isInfixOf` s && "export-shielding: ok" `isInfixOf` s && "open-import: ok" `isInfixOf` s)
  return ()

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- Elliot.go option args
  if predicate value
    then return ()
    else do
      putStrLn ("cog failed for " ++ option ++ ": " ++ value)
      exitFailure
