module Elliot.Cog where

import Data.List
import Robocop.ModuleTransfer
import System.Directory
import System.FilePath

cogModuleTransferLineEndings :: IO String
cogModuleTransferLineEndings = do
  lf <- discoverFixture "source-lf.hs"
  crlf <- discoverFixture "source-crlf.hs"
  case (lf, crlf) of
    (Just lfPath, Just crlfPath) -> do
      lfOutput <- transferOutputs lfPath
      crlfOutput <- transferOutputs crlfPath
      pure
        ( if lfOutput == crlfOutput
            then "cog-module-transfer-line-endings: ok"
            else "cog-module-transfer-line-endings: fail"
        )
    _ -> pure "cog-module-transfer-line-endings: fail\nfixture: missing"

cogModuleTransferBindings :: IO String
cogModuleTransferBindings = do
  fixture <- discoverFixture "source-lf.hs"
  case fixture of
    Nothing -> pure "cog-module-transfer-bindings: fail\nfixture: missing"
    Just path -> do
      listed <- elliotModuleTransferList path
      planned <- elliotModuleTransferPlan path "Demo.Target" ["alpha"]
      modulePlan <- elliotModuleTransferPlan path "Demo.Target" ["module"]
      importPlan <- elliotModuleTransferPlan path "Demo.Target" ["import"]
      ranged <- elliotModuleTransferPlan path "Demo.Target" ["lines:5-6"]
      atRanged <- elliotModuleTransferPlan path "Demo.Target" ["@5-6"]
      pure
        ( if bindingSelectionOk listed planned modulePlan importPlan ranged atRanged
            then "cog-module-transfer-bindings: ok"
            else "cog-module-transfer-bindings: fail"
        )

transferOutputs :: FilePath -> IO [String]
transferOutputs path =
  sequence
    [ elliotModuleTransferList path,
      elliotModuleTransferAudit path,
      elliotModuleTransferPlan path "Demo.Target" ["alpha"],
      elliotModuleTransferDiff path "Demo.Target" ["alpha"]
    ]

bindingSelectionOk :: String -> String -> String -> String -> String -> String -> Bool
bindingSelectionOk listed planned modulePlan importPlan ranged atRanged =
  not ("module [FunctionBinding]" `isInfixOf` listed)
    && not ("import [FunctionBinding]" `isInfixOf` listed)
    && "alpha [FunctionBinding] lines 5-6" `isInfixOf` listed
    && countText "alpha [FunctionBinding]" listed == 1
    && "lines: 5-6" `isInfixOf` planned
    && "alpha :: Int -> Int" `isInfixOf` planned
    && "alpha n = n + 1" `isInfixOf` planned
    && "unknown symbol: module" `isInfixOf` modulePlan
    && "unknown symbol: import" `isInfixOf` importPlan
    && "lines: 5-6" `isInfixOf` ranged
    && "lines: 5-6" `isInfixOf` atRanged

countText :: String -> String -> Int
countText needle haystack =
  length (filter (isPrefixOf needle) (tails haystack))

discoverFixture :: FilePath -> IO (Maybe FilePath)
discoverFixture name = firstExisting (fixtureCandidates name)

fixtureCandidates :: FilePath -> [FilePath]
fixtureCandidates name =
  [ "src" </> "elliot" </> "cog" </> "fixtures" </> "module-transfer" </> name,
    "cog" </> "fixtures" </> "module-transfer" </> name,
    "machine.gizmo" </> "elliot.wires" </> "projects" </> "elliot" </> "src" </> "elliot" </> "cog" </> "fixtures" </> "module-transfer" </> name
  ]

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = pure Nothing
firstExisting (path : rest) = do
  exists <- doesFileExist path
  if exists
    then pure (Just path)
    else firstExisting rest
