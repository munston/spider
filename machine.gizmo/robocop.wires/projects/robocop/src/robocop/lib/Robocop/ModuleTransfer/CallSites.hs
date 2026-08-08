module Robocop.ModuleTransfer.CallSites where

import Data.List
import Robocop.FileEdit.Grep
import Robocop.HsText
import Robocop.ModuleTransfer.Apply
import Robocop.ModuleTransfer.Build
import Robocop.ModuleTransfer.Parse
import Robocop.ModuleTransfer.Types
import Robocop.ReadWriteAndType (fileTextBody, readFileText)
import System.Directory
import System.FilePath

attachCallSites :: FilePath -> TransferPlan -> IO TransferPlan
attachCallSites sourcePath plan = do
  sourceAbs <- makeAbsolute sourcePath
  case findWiresRoot sourceAbs of
    Nothing -> pure plan
    Just wiresRoot -> do
      sites <- concat <$> mapM (symbolSites wiresRoot sourceAbs) (planSymbols plan)
      pure
        plan
          { planCallSites = sites,
            planCallSiteRoot = wiresRoot
          }

-- | Every module under the wires root whose import of the source module must be
-- redirected to the target, paired with its rewritten contents.
--
-- A transfer that moves bindings out of a module without redirecting the modules
-- that import it leaves the tree unbuildable, so these rewrites belong in the
-- same patch as the transfer itself.
consumerRewrites :: FilePath -> TransferPlan -> IO [(FilePath, String)]
consumerRewrites sourcePath plan = do
  sourceAbs <- makeAbsolute sourcePath
  case findWiresRoot sourceAbs of
    Nothing -> pure []
    Just wiresRoot -> do
      candidates <- haskellFilesUnder wiresRoot
      rewrites <- mapM (consumerRewrite sourceAbs plan) candidates
      pure [entry | Just entry <- rewrites]

consumerRewrite :: FilePath -> TransferPlan -> FilePath -> IO (Maybe (FilePath, String))
consumerRewrite sourceAbs plan path = do
  candidate <- makeAbsolute path
  if candidate == sourceAbs
    then pure Nothing
    else do
      body <- readFileStrict path
      let rewritten = rewriteConsumerImport (planSourceModule plan) (planTargetModule plan) body
      pure (if rewritten == body then Nothing else Just (path, rewritten))

haskellFilesUnder :: FilePath -> IO [FilePath]
haskellFilesUnder root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else do
      entries <- listDirectory root
      fmap concat $
        mapM
          ( \entry ->
              if ignoredTreeEntry entry
                then pure []
                else do
                  let path = root </> entry
                  isDir <- doesDirectoryExist path
                  if isDir
                    then haskellFilesUnder path
                    else pure [path | takeExtension path == ".hs"]
          )
          entries

ignoredTreeEntry :: FilePath -> Bool
ignoredTreeEntry entry =
  entry `elem` ["dist-newstyle", ".buttons", "bin", ".wires-verification", ".wires-cabal"]

readFileStrict :: FilePath -> IO String
readFileStrict path = fileTextBody <$> readFileText path

planSymbols :: TransferPlan -> [String]
planSymbols =
  nub . filter (not . isRangeSelector) . map actionSymbol . planActions

isRangeSelector :: String -> Bool
isRangeSelector = ("lines:" `isPrefixOf`)

symbolSites :: FilePath -> FilePath -> String -> IO [CallSite]
symbolSites wiresRoot sourceAbs symbol = do
  hits <- collectHits isHs wiresRoot wiresRoot symbol
  mapM (toCallSite wiresRoot sourceAbs symbol) hits
  where
    isHs name = takeExtension name == ".hs"

toCallSite :: FilePath -> FilePath -> String -> (FilePath, Int, String) -> IO CallSite
toCallSite wiresRoot sourceAbs symbol (relative, lineNo, line) = do
  let absolute = normalise (wiresRoot </> relative)
  textResult <- readPathText absolute
  let moduleName = either (const "") parseModuleHeader textResult
  pure
    CallSite
      { callSiteSymbol = symbol,
        callSiteFile = cleanRelative relative,
        callSiteModule = moduleName,
        callSiteLine = lineNo,
        callSiteText = trimLine line,
        callSiteSource = normalise absolute == normalise sourceAbs
      }

findWiresRoot :: FilePath -> Maybe FilePath
findWiresRoot path
  | takeExtension (takeFileName path) == ".wires" = Just path
  | parent == path = Nothing
  | otherwise = findWiresRoot parent
  where
    parent = takeDirectory path

cleanRelative :: FilePath -> FilePath
cleanRelative relative =
  case splitDirectories relative of
    "." : rest -> joinPath rest
    _ -> relative
