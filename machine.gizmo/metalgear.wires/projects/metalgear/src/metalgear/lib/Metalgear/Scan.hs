module Metalgear.Scan where

import Control.Exception
import Data.List
import Metalgear.Model
import System.Directory
import System.FilePath

data Finding = Finding
  { findingCapability :: String,
    findingGear :: String,
    findingFailures :: [String]
  }
  deriving (Eq, Show)

scanPlan :: FilePath -> IO [Finding]
scanPlan root = concat <$> mapM (scanCapability root) recoveryPlan

scanCapability :: FilePath -> Capability -> IO [Finding]
scanCapability root capability = mapM scan (capabilityEvidence capability)
  where
    scan evidence = do
      let path = root </> evidencePath evidence
      present <- doesFileExist path
      body <- if present then catch (readFile path) unreadable else pure ""
      let missing = [token | token <- evidenceTokens evidence, token `isInfixOf` body == False]
          failures = ["missing file " ++ evidencePath evidence | not present] ++ map ("missing token " ++) missing
      pure (Finding (capabilityName capability) (evidenceGear evidence) failures)
    unreadable :: IOException -> IO String
    unreadable _ = pure ""

healthy :: [Finding] -> Bool
healthy = all (null . findingFailures)

renderFindings :: [Finding] -> String
renderFindings findings =
  unlines
    ( ["metalgear operability: " ++ tag (healthy findings)]
        ++ [ findingCapability finding ++ "/" ++ findingGear finding ++ ": " ++ tag (null (findingFailures finding))
             | finding <- findings
           ]
        ++ ["failure: " ++ failure | finding <- findings, failure <- findingFailures finding]
    )
  where
    tag True = "ok"
    tag False = "failed"
