module Merlin.Scan where

import Data.Char
import Data.List
import Merlin.Scan.Guards
import Merlin.Scan.Shielding
import Merlin.Types
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

scanPath :: FilePath -> IO Report
scanPath root0 = do
  root <- makeAbsolute root0
  files <- sourceFiles root
  issues <- fmap concat (mapM (scanFile root) files)
  pure (Report root (length files) issues)

sourceFiles :: FilePath -> IO [FilePath]
sourceFiles root = do
  isFile <- doesFileExist root
  if isFile then pure [root | source root] else visit root
  where
    source p = any (`isSuffixOf` p) [".hs", ".lhs", ".ts", ".js", ".py", ".c", ".cpp", ".h", ".bat", ".sh"]
    skip n = n `elem` [".git", "dist-newstyle", "node_modules", "dist"]
    visit d = do
      names <- sort <$> listDirectory d
      fmap concat $
        mapM
          ( \n ->
              if skip n
                then pure []
                else do
                  let p = d </> n
                  isD <- doesDirectoryExist p
                  if isD then visit p else pure [p | source p]
          )
          names

scanFile :: FilePath -> FilePath -> IO [Issue]
scanFile root file = do
  text <- RW.readFileStrict file
  let fileLines = lines text
      continuations = importContinuationLines fileLines
  pure (scanGeneratedCog root file fileLines ++ concat (zipWith (scanLine root file continuations) [1 ..] fileLines))

scanGeneratedCog :: FilePath -> FilePath -> [String] -> [Issue]
scanGeneratedCog root file fileLines
  | isCogMain,
    not generated =
      [Issue rel 1 Error "manual-cog-implementation" "cog/CogMain.hs must be generated from go-is routes"]
  | otherwise = []
  where
    rel = makeRelative root file
    components = splitDirectories (normalise file)
    isCogMain =
      case reverse components of
        "CogMain.hs" : "cog" : _ -> True
        _ -> False
    generated =
      case fileLines of
        firstLine : _ -> "generated-by: gofur codegen" `isInfixOf` firstLine
        [] -> False

scanLine :: FilePath -> FilePath -> [Int] -> Int -> String -> [Issue]
scanLine root file continuations n line
  | "merlin: allow" `isInfixOf` map toLower line = []
  | otherwise =
      genericIssues
        ++ scanShieldingLine root file continuations n line
        ++ scanGuardBypassLine root file n line
  where
    rel = makeRelative root file
    issue sev rule = Issue rel n sev rule line
    genericIssues =
      [ issue Warning "incomplete-marker" | any (`isInfixOf` line) ["TODO", "FIXME"] ]
        ++ [ issue Warning "mock-language" | any (`isInfixOf` map toLower line) ["mock", "stub", "dummy", "fake", "placeholder"] ]
        ++ [ issue Warning "test-skip" | any (`isInfixOf` line) ["describe.skip", "it.skip", "test.skip", "xit("] ]
        ++ [ issue Error "placeholder-throw" | "throw" `isInfixOf` line && "placeholder" `isInfixOf` map toLower line ]
        ++ [ issue Error "shallow-dexter-submit" | shallowDexterSubmitLine line ]

shallowDexterSubmitLine :: String -> Bool
shallowDexterSubmitLine line =
  let lower = map toLower line
   in "submitatlasjobviadexter" `isInfixOf` lower
        && "submit-job" `isInfixOf` line
        && not ("deep-submit-job" `isInfixOf` line)
        && not ("merlin: allow shallow-dexter-submit" `isInfixOf` lower)