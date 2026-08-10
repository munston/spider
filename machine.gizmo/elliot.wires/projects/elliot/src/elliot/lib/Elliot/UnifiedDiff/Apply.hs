module Elliot.UnifiedDiff.Apply where

import Robocop.FileEdit.Path
import Elliot.HsContract
import Robocop.ModuleTransfer.Build
import Elliot.UnifiedDiff
import qualified ReadWriteAndType as RW

-- Isolated academy copies are not Forks branches. Elliot still owns the
-- guarded effect: parse the Dexter JSON diff, re-read, apply, and write.
elliotJsonDiffApply :: FilePath -> FilePath -> IO String
elliotJsonDiffApply repoRoot diffPath = do
  diffResult <- readPathText diffPath
  case diffResult of
    Left err -> pure (failure ("diff: " ++ err))
    Right diffText ->
      case parseJsonDiff diffText of
        Left err -> pure (failure err)
        Right (target, hunks) ->
          case guardRepairRepoPath repoRoot target of
            Left err -> pure (failure err)
            Right absoluteTarget -> do
              currentResult <- readPathText absoluteTarget
              case currentResult of
                Left err -> pure (failure ("current file: " ++ err))
                Right current ->
                  case applyHunks current hunks of
                    Left err -> pure (failure err)
                    Right proposed ->
                      case validateRepairContent target proposed of
                        Left err -> pure (failure ("shielding rejected\n" ++ err))
                        Right () -> do
                          RW.writeFileTextAs absoluteTarget proposed
                          pure ("hs-json-diff-apply: ok\npath: " ++ target)

failure :: String -> String
failure message = "hs-json-diff-apply: " ++ message
