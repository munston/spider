{-# LANGUAGE ScopedTypeVariables #-}

module LlambdaMicron.Cog where

import Control.Exception
import Control.Monad
import qualified LlambdaMicron.Gearbox as Gearbox
import qualified LlambdaMicron.DecisionLedger as Ledger
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

cogCommandSurface :: [String] -> String
cogCommandSurface commands =
  tagged "cog-micron-command-surface" (commands == ["ship", "land", "crash", "receive", "safety-advance"])

cogCollectionLayouts :: (Maybe FilePath -> IO FilePath) -> IO String
cogCollectionLayouts resolve = do
  temp <- getTemporaryDirectory
  let fixture = temp </> "llambda-micron-cog-layouts"
      machine = fixture </> "machine.gizmos"
      micron = fixture </> "micron.gizmos"
      invalid = fixture </> "invalid.gizmos"
  ignore (removePathForcibly fixture)
  createDirectoryIfMissing True (machine </> "machine.gizmo")
  createDirectoryIfMissing True (micron </> "bin")
  createDirectoryIfMissing True invalid
  RW.writeFileTextAs (micron </> "bin" </> "llambda-micron.exe") "fixture"
  machineResolved <- resolve (Just machine)
  micronResolved <- resolve (Just micron)
  invalidResult <- try (resolve (Just invalid)) :: IO (Either SomeException FilePath)
  expectedMachine <- canonicalizePath machine
  expectedMicron <- canonicalizePath micron
  ignore (removePathForcibly fixture)
  pure $
    tagged
      "cog-micron-collection-layouts"
      ( machineResolved == expectedMachine
          && micronResolved == expectedMicron
          && either (const True) (const False) invalidResult
      )

cogBuildClassification :: (String -> String) -> (FilePath -> String) -> String
cogBuildClassification success unavailable =
  tagged
    "cog-micron-build-classification"
    ( "landed and built" `contains` success "compiler report"
        && not ("landed and built" `contains` unavailable "missing.gadgets")
        && "landed; no authority to build" `contains` unavailable "missing.gadgets"
    )

cogBuildDispatch :: (IO String -> IO String) -> IO String
cogBuildDispatch runBuild = do
  success <- runBuild (pure "compiler report")
  failed <- try (runBuild (fail "predictable compiler failure")) :: IO (Either SomeException String)
  pure $
    tagged
      "cog-micron-build-dispatch"
      ( "landed and built" `contains` success
          && either (const True) (not . contains "landed and built") failed
      )

cogGearbox :: IO String
cogGearbox = do
  maturity <- Gearbox.inspect
  let failures = Gearbox.maturityFailures maturity
      countOk = Gearbox.maturityGearCount maturity >= Gearbox.maturityGearFloor maturity
      mockOk = Gearbox.mutationDetected maturity
      ok = countOk && null failures && mockOk
  pure $
    unlines
      [ tagged "cog-micron-gearbox" ok,
        "gear-count: " ++ show (Gearbox.maturityGearCount maturity),
        "gear-floor: " ++ show (Gearbox.maturityGearFloor maturity),
        "coherence: " ++ show (length failures),
        tagged "mock-detected" mockOk,
        "decision-ids: " ++ unwords (map Ledger.decisionId Ledger.decisions)
      ]

tagged :: String -> Bool -> String
tagged name ok = name ++ ": " ++ if ok then "ok" else "failed"

contains :: String -> String -> Bool
contains needle haystack = any (needle `prefix`) (tails haystack)
  where
    prefix [] _ = True
    prefix _ [] = False
    prefix (a : as) (b : bs) = a == b && prefix as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

ignore :: IO () -> IO ()
ignore action = action `catch` \(_ :: SomeException) -> pure ()
