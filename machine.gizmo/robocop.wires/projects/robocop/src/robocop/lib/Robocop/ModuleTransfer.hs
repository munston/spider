module Robocop.ModuleTransfer where

import Data.List
import Robocop.ModuleTransfer.Apply
import Robocop.ModuleTransfer.Audit
import Robocop.ModuleTransfer.Build
import Robocop.ModuleTransfer.CallSites
import Robocop.ModuleTransfer.Diff
import Robocop.ModuleTransfer.Parse
import Robocop.ModuleTransfer.Patch
import Robocop.ModuleTransfer.Types
import System.Directory
import System.FilePath
import System.IO
import qualified ReadWriteAndType as RW

elliotModuleTransferList :: FilePath -> IO String
elliotModuleTransferList path = do
  result <- readPathText path
  pure (either id (listBindingsReport path) result)

elliotModuleTransferAudit :: FilePath -> IO String
elliotModuleTransferAudit path = do
  result <- readPathText path
  pure (either id (auditLineLimit path) result)

elliotModuleTransferAuditTree :: FilePath -> IO String
elliotModuleTransferAuditTree root = auditTreeReport root

-- | Pull an explicit destination source-root out of the selector list.
--
-- "--into <root>" names the directory the target module is written under, which
-- is how a module moves to a different package. Without it the target stays in
-- the source package, which is the within-package rearrangement case.
extractDestination :: [String] -> (Maybe FilePath, [String])
extractDestination tokens =
  case break (== "--into") tokens of
    (before, "--into" : root : after) -> (Just root, before ++ after)
    _ -> (Nothing, tokens)

elliotModuleTransferPlan :: FilePath -> String -> [String] -> IO String
elliotModuleTransferPlan sourcePath targetModule symbols = do
  let (destination, selectors) = extractDestination symbols
  sourceResult <- readPathText sourcePath
  case sourceResult of
    Left err -> pure err
    Right sourceText -> do
      let targetPath = targetPathInto destination sourcePath targetModule
      targetText <- readPathTextOptional targetPath
      case buildTransferPlan sourcePath targetPath sourceText targetText targetModule selectors of
        Left err -> pure err
        Right plan -> renderSemanticPlan <$> attachCallSites sourcePath plan

elliotModuleTransferDiff :: FilePath -> String -> [String] -> IO String
elliotModuleTransferDiff sourcePath targetModule symbols = do
  let (destination, selectors) = extractDestination symbols
  sourceResult <- readPathText sourcePath
  case sourceResult of
    Left err -> pure err
    Right sourceText -> do
      let targetPath = targetPathInto destination sourcePath targetModule
      targetText <- readPathTextOptional targetPath
      case buildTransferPlan sourcePath targetPath sourceText targetText targetModule selectors of
        Left err -> pure err
        Right plan -> do
          reported <- attachCallSites sourcePath plan
          pure
            ( unlines
                [ renderSemanticPlan reported,
                  "",
                  renderUnifiedTransferDiff reported
                ]
            )

elliotModuleTransferPatch :: String -> FilePath -> FilePath -> String -> [String] -> IO String
elliotModuleTransferPatch agent repoRoot source targetModule symbols = do
  let (destinationRaw, selectors) = extractDestination symbols
  sourceAbs <- resolveWorkPath repoRoot source
  destination <- mapM (resolveWorkPath repoRoot) destinationRaw
  sourceResult <- readPathText sourceAbs
  case sourceResult of
    Left err -> pure err
    Right sourceText -> do
      let targetPath = targetPathInto destination sourceAbs targetModule
      targetText <- readPathTextOptional targetPath
      case applyTransferPlan sourceAbs targetPath sourceText targetText targetModule selectors of
        Left err -> pure err
        Right applied -> do
          reported <- attachCallSites sourceAbs (appliedPlan applied)
          rewrites <- consumerRewrites sourceAbs reported
          let reportedApplied =
                applied {appliedPlan = reported, appliedConsumers = rewrites}
          case relativizeApplied repoRoot reportedApplied of
            Left relErr -> pure relErr
            Right relApplied ->
              pure (renderForkPatchJson agent (patchTitle relApplied) relApplied)

elliotModuleTransferSubmit ::
  FilePath ->
  String ->
  Bool ->
  (FilePath -> IO String) ->
  FilePath ->
  String ->
  [String] ->
  IO String
-- | Apply a binding move and return the rewritten source and target texts.
--
-- Consumer import rewrites are omitted on purpose. Helper extraction into a
-- new gadget must leave existing importers talking to the original module,
-- which then imports the moved names. Redirecting every consumer at the
-- source module name is what turned a Git peel into a Main.hs rewrite.
applyBindingTexts ::
  FilePath ->
  FilePath ->
  String ->
  String ->
  String ->
  [String] ->
  Either String (String, String, [String])
applyBindingTexts sourcePath targetPath sourceText targetText targetModule selectors =
  case applyTransferPlan sourcePath targetPath sourceText targetText targetModule selectors of
    Left err -> Left err
    Right applied ->
      Right
        ( appliedSourceText applied,
          appliedTargetText applied,
          map actionSymbol (planActions (appliedPlan applied))
        )

elliotModuleTransferSubmit repoRoot agent apply submitFn source targetModule symbols = do
  json <- elliotModuleTransferPatch agent repoRoot source targetModule symbols
  if not ("LS_FORK_JSON_PATCH_V1" `isInfixOf` json)
    then pure json
    else
      if apply
        then do
          RW.withTempFilePath "elliot-module-transfer-" $ \path -> do
            RW.writeFileTextAs path json
            out <- submitFn path
            pure ("module-transfer-submit: ok\n" ++ out)
        else pure ("module-transfer-submit: dry-run (apply=false in config)\n" ++ json)

resolveWorkPath :: FilePath -> FilePath -> IO FilePath
resolveWorkPath repoRoot path =
  if isAbsolute path
    then pure (normalise path)
    else do
      cwd <- getCurrentDirectory
      let base = if null repoRoot then cwd else normalise repoRoot
       in pure (normalise (base </> path))

listBindingsReport :: FilePath -> String -> String
listBindingsReport path text =
  let header = parseModuleHeader text
      spans = parseBindingsNumbered text
   in unlines
        ( [ "module-transfer-list:",
            "  file: " ++ path,
            "  module: " ++ header,
            "  lines: " ++ show (RW.lineCount text),
            "  limit: " ++ show maxHsLines,
            "  status: " ++ lineStatus (RW.lineCount text),
            "  bindings: " ++ show (length spans),
            "  selectors: <symbol> | lines:START-END | @START-END"
          ]
            ++ map renderBinding spans
        )

renderBinding :: BindingSpan -> String
renderBinding binding =
  "  "
    ++ bindingName binding
    ++ " ["
    ++ show (bindingKind binding)
    ++ "] lines "
    ++ show (bindingStartLine binding)
    ++ "-"
    ++ show (bindingEndLine binding)