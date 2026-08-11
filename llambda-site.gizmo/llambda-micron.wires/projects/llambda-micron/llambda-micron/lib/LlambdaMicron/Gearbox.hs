module LlambdaMicron.Gearbox where

import Data.List
import qualified LlambdaMicron.DecisionLedger as Ledger
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

data Gear = Gear
  { gearName :: String,
    gearPath :: FilePath,
    gearTokens :: [String]
  }

data Maturity = Maturity
  { maturityGearCount :: Int,
    maturityGearFloor :: Int,
    maturityFailures :: [String],
    maturityTexts :: [(Gear, String)]
  }

gearFloor :: Int
gearFloor = 7

inspect :: IO Maturity
inspect = do
  root <- collectionRoot
  let gears = canonicalGears root
  texts <- mapM load gears
  pure
    Maturity
      { maturityGearCount = length texts,
        maturityGearFloor = gearFloor,
        maturityFailures = failures texts ++ decisionClosureFailures texts,
        maturityTexts = texts
      }

canonicalGears :: FilePath -> [Gear]
canonicalGears root =
  [ Gear "micron" (root </> "llambda-site.gizmo/llambda-micron.wires/projects/llambda-micron/llambda-micron/lib/LlambdaMicron.hs") ["OperationsHost.scratchpadLandJsonFile", "GizmoRuntime.dispatch", "landed and built", "llambda-micron.exe"],
    Gear "connector" (root </> "llambda-site.gizmo/aws-host.wires/projects/aws-host/local-connector/app/Landing.hs") ["landed and built", "landed, promoted, and synchronized:", "build_ok"],
    Gear "governance" (root </> "machine.gizmo/gizmos-and-gadgets.wires/projects/operations-hs/src/operations-hs/lib/OperationsHost.hs") ["scratchpadLandJsonFile", "scratchpadSubmit", "gadgetPromote", "worktreeGuardCli"],
    Gear "runtime" (root </> "machine.gizmo/gizmos-and-gadgets.wires/projects/gizmo-runtime/src/gizmo-runtime/lib/GizmoRuntime.hs") ["gadget-onepush", "createGizmosRoot", "llambda-micron.exe"],
    Gear "shipping" (root </> "machine.gizmo/elliot.wires/projects/elliot/src/elliot/lib/Elliot/Ship.hs") ["GizmoRuntime.cleanGadget", "tar", "shipStaged"],
    Gear "cog" (root </> "llambda-site.gizmo/llambda-micron.wires/projects/llambda-micron/llambda-micron/lib/LlambdaMicron/Cog.hs") ["cog-micron-command-surface", "cog-micron-build-dispatch", "cog-micron-gearbox"],
    Gear "gearbox" (root </> "llambda-site.gizmo/llambda-micron.wires/projects/llambda-micron/llambda-micron/lib/LlambdaMicron/Gearbox.hs") ["MICRON-GEARBOX-MATURITY", "decisionClosureFailures", "mutationDetected"]
  ]

load :: Gear -> IO (Gear, String)
load gear = do
  text <- RW.readFileStrict (gearPath gear)
  length text `seq` pure (gear, text)

failures :: [(Gear, String)] -> [String]
failures texts =
  [ gearName gear ++ ": missing token " ++ token
    | (gear, text) <- texts,
      token <- gearTokens gear,
      not (token `isInfixOf` text)
  ]
    ++ mutual "micron" "connector" "landed and built" texts
    ++ mutual "micron" "governance" "scratchpadLandJsonFile" texts
    ++ mutual "micron" "runtime" "gadget-onepush" texts
    ++ mutual "micron" "runtime" "llambda-micron.exe" texts

-- LLAMBDA-DESIGN:MICRON-GEARBOX-MATURITY
decisionClosureFailures :: [(Gear, String)] -> [String]
decisionClosureFailures texts =
  [ Ledger.decisionId decision ++ ": marker missing from implementation gears"
    | decision <- Ledger.decisions,
      not (any (Ledger.decisionMarker decision `isInfixOf`) (map snd texts))
  ]
    ++ [ Ledger.decisionId decision ++ ": cog route missing"
         | decision <- Ledger.decisions,
           not
             ( maybe False (Ledger.decisionCog decision `isInfixOf`) (lookupText "micron" texts)
                 || maybe False (Ledger.decisionCog decision `isInfixOf`) (lookupText "cog" texts)
             )
       ]
    ++ [ Ledger.decisionId decision ++ ": ledger names absent gear " ++ label
         | decision <- Ledger.decisions,
           label <- Ledger.decisionGears decision,
           lookupText label texts == Nothing
       ]

mutual :: String -> String -> String -> [(Gear, String)] -> [String]
mutual left right token texts =
  case (lookupText left texts, lookupText right texts) of
    (Just a, Just b)
      | token `isInfixOf` a && token `isInfixOf` b -> []
      | otherwise -> [left ++ "-" ++ right ++ ": incoherent token " ++ token]
    _ -> [left ++ "-" ++ right ++ ": missing mutual gear"]

lookupText :: String -> [(Gear, String)] -> Maybe String
lookupText name texts = lookup name [(gearName gear, text) | (gear, text) <- texts]

mutationDetected :: Maturity -> Bool
mutationDetected maturity =
  all
    (\damaged -> length damaged < gearFloor || not (null (failures damaged)))
    [take i texts ++ drop (i + 1) texts | i <- [0 .. length texts - 1]]
  where
    texts = maturityTexts maturity

collectionRoot :: IO FilePath
collectionRoot = getCurrentDirectory >>= ascend 18
  where
    marker = "llambda-site.gizmo" </> "llambda-micron.wires" </> "projects" </> "llambda-micron" </> "llambda-micron" </> "lib" </> "LlambdaMicron.hs"
    ascend 0 path = fail ("llambda collection root not found from " ++ path)
    ascend remaining path = do
      found <- doesFileExist (path </> marker)
      if found
        then pure path
        else do
          let parent = takeDirectory path
          if parent == path
            then fail ("llambda collection root not found from " ++ path)
            else ascend (remaining - 1) parent
