module Main where

import Control.Exception
import Data.List
import qualified Elliot
import System.Directory
import System.Exit
import System.FilePath

main :: IO ()
main = do
  runCase "--list" [] (\s -> "--list" `isInfixOf` s)
  runCase "config" [] (\s -> "config" `isInfixOf` s)
  runCase "check" [] (\s -> "check" `isInfixOf` s)
  runCase "clean" [] (\s -> "cleaned" `isInfixOf` s)
  runCase "install" [] (\s -> "installed" `isInfixOf` s)
  runCase "surface" [] (\s -> "surface" `isInfixOf` s)
  runCase "resolve" ["program"] (\s -> "resolve" `isInfixOf` s)
  runCase "wires" ["args"] (\s -> "wires" `isInfixOf` s)
  runCase "forks" ["repo", "args"] (\s -> "forks" `isInfixOf` s)
  runCase "submit" ["json-file", "repo"] (\s -> "submit" `isInfixOf` s)
  runCase "assist-submit" ["json-file", "repo"] (\s -> "assist-submit: ok" `isInfixOf` s)
  runCase "amalgamate" ["repo"] (\s -> "amalgamate" `isInfixOf` s)
  runCase "promote" ["repo"] (\s -> "promote" `isInfixOf` s)
  runCase "create-agent-gizmo" ["gizmo", "engine"] (\s -> "create-agent-gizmo" `isInfixOf` s)
  runCase "delete-gizmo-path" ["path"] (\s -> "delete-gizmo-path" `isInfixOf` s)
  runCase "check-gizmo-isolated" ["ring.gizmo"] (\s -> "gizmo not isolated" `isInfixOf` s)
  runCase "collections" [] (\s -> "collection" `isInfixOf` s)
  runCase "shielding-contract" [] shieldingContractOk
  runCase "shielding-reject" [] shieldingRejectOk
  runModuleTransferFixtures
  runCallSiteFixture
  runTargetInsertionFixtures

runCase :: String -> [String] -> (String -> Bool) -> IO ()
runCase option args predicate = do
  value <- Elliot.go option args
  if predicate value
    then return ()
    else failCog (option ++ ": " ++ value)

runModuleTransferFixtures :: IO ()
runModuleTransferFixtures = do
  lfPath <- fixturePath "source-lf.hs"
  crlfPath <- fixturePath "source-crlf.hs"
  lf <- moduleTransferOutputs lfPath
  crlf <- moduleTransferOutputs crlfPath
  if lf /= crlf
    then failCog "module-transfer LF and CRLF outputs differ"
    else return ()
  listed <- Elliot.go "module-transfer-list" [lfPath]
  planned <- Elliot.go "module-transfer-plan" [lfPath, "Demo.Target", "alpha"]
  modulePlan <- Elliot.go "module-transfer-plan" [lfPath, "Demo.Target", "module"]
  importPlan <- Elliot.go "module-transfer-plan" [lfPath, "Demo.Target", "import"]
  ranged <- Elliot.go "module-transfer-plan" [lfPath, "Demo.Target", "lines:5-6"]
  atRanged <- Elliot.go "module-transfer-plan" [lfPath, "Demo.Target", "@5-6"]
  if bindingSelectionOk listed planned modulePlan importPlan ranged atRanged
    then return ()
    else failCog "module-transfer binding selection"


runCallSiteFixture :: IO ()
runCallSiteFixture = do
  temp <- getTemporaryDirectory
  bracket
    (prepareCallSiteCase temp)
    removePathForcibly
    verifyCallSiteCase

prepareCallSiteCase :: FilePath -> IO FilePath
prepareCallSiteCase temp = do
  sourceFixture <- fixturePath "source-lf.hs"
  consumerFixture <- fixturePath "call-site-consumer.hs"
  caseDir <- createTempDirectory temp "elliot-call-sites-"
  let demoDir = caseDir </> "sample.wires" </> "projects" </> "sample" </> "lib" </> "Demo"
  createDirectoryIfMissing True demoDir
  copyFile sourceFixture (demoDir </> "Source.hs")
  copyFile consumerFixture (demoDir </> "Consumer.hs")
  pure caseDir

verifyCallSiteCase :: FilePath -> IO ()
verifyCallSiteCase caseDir = do
  let sourcePath =
        caseDir
          </> "sample.wires"
          </> "projects"
          </> "sample"
          </> "lib"
          </> "Demo"
          </> "Source.hs"
  planned <- Elliot.go "module-transfer-plan" [sourcePath, "Demo.Target", "alpha"]
  diffed <- Elliot.go "module-transfer-diff" [sourcePath, "Demo.Target", "alpha"]
  if callSiteReportOk planned && callSiteReportOk diffed
    then pure ()
    else failCog ("module-transfer call-site report: " ++ planned)

callSiteReportOk :: String -> Bool
callSiteReportOk rendered =
  "call-sites:" `isInfixOf` rendered
    && "external-hits: 1" `isInfixOf` rendered
    && "Demo.Consumer" `isInfixOf` rendered
    && "Consumer.hs:" `isInfixOf` rendered
    && "[external]" `isInfixOf` rendered

runTargetInsertionFixtures :: IO ()
runTargetInsertionFixtures = do
  runTargetInsertionFixture "target-one-line-lf.hs" "insertion-source-lf.hs"
  runTargetInsertionFixture "target-one-line-crlf.hs" "insertion-source-crlf.hs"
  runTargetInsertionFixture "target-bare-where-lf.hs" "insertion-source-lf.hs"
  runTargetInsertionFixture "target-bare-where-crlf.hs" "insertion-source-crlf.hs"

runTargetInsertionFixture :: FilePath -> FilePath -> IO ()
runTargetInsertionFixture targetName sourceName = do
  temp <- getTemporaryDirectory
  bracket
    (prepareTransferCase temp targetName sourceName)
    removePathForcibly
    verifyTransferCase

prepareTransferCase :: FilePath -> FilePath -> FilePath -> IO FilePath
prepareTransferCase temp targetName sourceName = do
  sourceFixture <- fixturePath sourceName
  targetFixture <- fixturePath targetName
  caseDir <- createTempDirectory temp "elliot-target-insertion-"
  let demoDir = caseDir </> "lib" </> "Demo"
  createDirectoryIfMissing True demoDir
  copyFile sourceFixture (demoDir </> "Source.hs")
  copyFile targetFixture (demoDir </> "Target.hs")
  writeFile
    (caseDir </> "elliot.config")
    ( unlines
        [ "repo=" ++ caseDir,
          "agent=ed",
          "apply=false"
        ]
    )
  return caseDir

verifyTransferCase :: FilePath -> IO ()
verifyTransferCase caseDir =
  withCurrentDirectory caseDir $ do
    rendered <- Elliot.go "module-transfer-patch" ["lib" </> "Demo" </> "Source.hs", "Demo.Target", "alpha"]
    if targetInsertionOk rendered
      then return ()
      else failCog ("module-transfer target insertion: " ++ rendered)

targetInsertionOk :: String -> Bool
targetInsertionOk rendered =
  "LS_FORK_JSON_PATCH_V1" `isInfixOf` rendered
    && countText "import Data.Map\\n" rendered == 1
    && countText "import Data.Set\\n" rendered == 0
    && "exports: unchanged" `isInfixOf` rendered
    && "imports: unchanged" `isInfixOf` rendered
    && "contract: declarations-only" `isInfixOf` rendered
    && "call-sites:" `isInfixOf` rendered
    && "external-hits: " `isInfixOf` rendered
    && "[external]" `isInfixOf` rendered
    && not ("gamma = 7\\nwhere\\n" `isInfixOf` rendered)
    && "gamma = 7\\n\\nalpha :: Int -> Int\\nalpha n = n + 1" `isInfixOf` rendered
    && "module Demo.Target" `isInfixOf` rendered
    && "(gamma)" `isInfixOf` rendered

moduleTransferOutputs :: FilePath -> IO [String]
moduleTransferOutputs path =
  sequence
    [ Elliot.go "module-transfer-list" [path],
      Elliot.go "module-transfer-audit" [path],
      Elliot.go "module-transfer-plan" [path, "Demo.Target", "alpha"],
      Elliot.go "module-transfer-diff" [path, "Demo.Target", "alpha"]
    ]

fixturePath :: FilePath -> IO FilePath
fixturePath name = resolveFixture candidates
  where
    relative = "cog" </> "fixtures" </> "module-transfer" </> name
    candidates =
      [ relative,
        "src" </> "elliot" </> relative,
        "machine.gizmo" </> "elliot.wires" </> "projects" </> "elliot" </> "src" </> "elliot" </> relative
      ]

resolveFixture :: [FilePath] -> IO FilePath
resolveFixture [] = failCog "module-transfer fixture not found"
resolveFixture (path : rest) = do
  exists <- doesFileExist path
  if exists
    then return path
    else resolveFixture rest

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

shieldingContractOk :: String -> Bool
shieldingContractOk value =
  "elliot-shielding-contract: ok" `isInfixOf` value
    && "import-shielding: rejected" `isInfixOf` value
    && "export-shielding: rejected" `isInfixOf` value
    && "open-import: accepted" `isInfixOf` value

shieldingRejectOk :: String -> Bool
shieldingRejectOk value =
  "elliot-shielding-reject: ok" `isInfixOf` value
    && "import-shielding: ok" `isInfixOf` value
    && "export-shielding: ok" `isInfixOf` value
    && "open-import: ok" `isInfixOf` value

failCog :: String -> IO a
failCog message = do
  putStrLn ("cog failed: " ++ message)
  exitFailure
