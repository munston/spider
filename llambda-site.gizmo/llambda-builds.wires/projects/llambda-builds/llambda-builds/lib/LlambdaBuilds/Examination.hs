-- | Full logical examination entry points for the llambda site boundary.
--
-- Each design decision that belongs to eddy's track (site, auth, browser relay,
-- packaging, deployment) is named in the inventory, bound to real artefacts,
-- exercised by a cog route, and defended by component gears so a mock of any
-- single surface fails coherency.
module LlambdaBuilds.Examination where

import Control.Monad
import Data.List
import LlambdaBuilds.Gearbox
import LlambdaBuilds.Gearbox.Mutation
import System.Directory
import System.FilePath

data VerifiedRoute = VerifiedRoute
  { routeOption :: String,
    routeArgs :: [String],
    routePrecog :: String
  }
  deriving (Eq, Show)

data Decision = Decision
  { decisionId :: String,
    decisionStage :: String,
    decisionText :: String,
    decisionArtefacts :: [FilePath],
    decisionCog :: String,
    decisionGears :: [String],
    decisionOwner :: String
  }

examinationRoutes :: [VerifiedRoute]
examinationRoutes =
  [ VerifiedRoute
      { routeOption = "cog-exam-inventory",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-exam-inventory: ok\" `isInfixOf` s && \"decision-count: \" `isInfixOf` s && \"eddy-decisions: \" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-exam-site-gears",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-exam-site-gears: ok\" `isInfixOf` s && \"site-gear-count-ok: ok\" `isInfixOf` s && \"site-gear-coherency-ok: ok\" `isInfixOf` s && \"site-mock-detected: ok\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-exam-artefacts",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-exam-artefacts: ok\" `isInfixOf` s && \"artefacts-missing: 0\" `isInfixOf` s"
      },
    VerifiedRoute
      { routeOption = "cog-exam-ship-inputs",
        routeArgs = [],
        routePrecog =
          "\\s -> \"cog-exam-ship-inputs: ok\" `isInfixOf` s && \"ship-inputs-ok: ok\" `isInfixOf` s"
      }
  ]

-- | Decisions that must hold for the public llambda surface.
--
-- Connector and Micron/governance decisions are owned by ed and edd; they are
-- listed so the inventory is whole, but their cogs and gears are their lanes.
eddyDecisions :: [Decision]
eddyDecisions =
  [ Decision
      "D-SITE-PROFORMA"
      "site-generate"
      "Site structure is declared by site.proforma and materialised by generateStaticSite"
      [ "llambda-site.gizmo/cloudflare.wires/site.proforma",
        "llambda-site.gizmo/cloudflare.wires/projects/cloudflare/src/cloudflare/lib/Cloudflare/Site/Proforma.hs",
        "llambda-site.gizmo/cloudflare.wires/projects/cloudflare/src/cloudflare/lib/Cloudflare/Site/Generate.hs"
      ]
      "cog-exam-site-gears"
      ["site-proforma", "site-generate"]
      "eddy",
    Decision
      "D-AUTH-FIREBASE"
      "browser-auth"
      "Browser sign-in is Firebase-backed and generated into static/auth.js"
      [ "llambda-site.gizmo/cloudflare.wires/projects/cloudflare/src/cloudflare/lib/Cloudflare/Site/AuthJs.hs",
        "llambda-site.gizmo/cloudflare.wires/projects/cloudflare/src/cloudflare/lib/Cloudflare/Site.hs"
      ]
      "cog-exam-site-gears"
      ["site-auth-js", "site-verify"]
      "eddy",
    Decision
      "D-RESULT-ENCRYPTION"
      "browser-relay"
      "Compilation reports leave the browser only as LLAMBDA_ENCRYPTED_RESULT_V1 AES-GCM envelopes"
      [ "llambda-site.gizmo/cloudflare.wires/projects/cloudflare/src/cloudflare/lib/Cloudflare/Site/InteractionCrypto.hs",
        "llambda-site.gizmo/cloudflare.wires/functions/api/interactions.js"
      ]
      "cog-exam-site-gears"
      ["interaction-crypto", "interactions-api"]
      "eddy",
    Decision
      "D-CONNECTOR-LOOPBACK"
      "browser-relay"
      "The browser reaches the local connector only on 127.0.0.1:48731; workers never call the machine"
      [ "llambda-site.gizmo/cloudflare.wires/projects/cloudflare/src/cloudflare/lib/Cloudflare/Site/Html.hs",
        "llambda-site.gizmo/cloudflare.wires/functions/api/interaction-bridge.js"
      ]
      "cog-exam-site-gears"
      ["site-chat", "interaction-bridge"]
      "eddy",
    Decision
      "D-SHIP-STRIP"
      "packaging"
      "Ship strips generated public and package trees so archives stay source-only"
      [ "llambda-site.gizmo/llambda-builds.wires/projects/llambda-builds/llambda-builds/lib/LlambdaBuilds.hs"
      ]
      "cog-exam-ship-inputs"
      ["builds-ship"]
      "eddy",
    Decision
      "D-LOCAL-VERIFY"
      "deployment"
      "Generated sites are verified locally for auth, login form, connector install, and loopback chat"
      [ "llambda-site.gizmo/cloudflare.wires/projects/cloudflare/src/cloudflare/lib/Cloudflare/Site.hs"
      ]
      "cog-exam-site-gears"
      ["site-verify", "site-auth-js"]
      "eddy",
    Decision
      "D-INSTALL-PACKAGES"
      "packaging"
      "MSIX/MSI install surfaces are published under /install and named in the proforma"
      [ "llambda-site.gizmo/cloudflare.wires/functions/install/llambda-local-connector.msix.js",
        "llambda-site.gizmo/cloudflare.wires/site.proforma"
      ]
      "cog-exam-artefacts"
      ["site-proforma"]
      "eddy"
  ]

peerPlaceholderDecisions :: [Decision]
peerPlaceholderDecisions =
  [ Decision
      "D-CONNECTOR-WATCHER"
      "connector"
      "Downloads watcher classifies landings and builds without mocking origin proof"
      ["llambda-site.gizmo/aws-host.wires/projects/aws-host/local-connector/"]
      "cog-exam-connector (ed)"
      ["connector-watcher", "origin-proof"]
      "ed",
    Decision
      "D-ENVELOPE-SCHEMA"
      "envelope"
      "Interaction envelopes validate schema, signature, and share tokens"
      ["llambda-site.gizmo/aws-host.wires/projects/aws-host/local-connector/"]
      "cog-exam-envelope (ed)"
      ["envelope-schema", "share-token"]
      "ed",
    Decision
      "D-MICRON-LAND"
      "governance"
      "Micron land/crash routes real OperationsHost stages and refuse live-tree discipline violations"
      ["llambda-site.gizmo/llambda-micron.wires/", "machine.gizmo/gizmos-and-gadgets.wires/projects/operations-hs/"]
      "cog-exam-micron (edd)"
      ["micron-dispatch", "worktree-guard"]
      "edd",
    Decision
      "D-SCRATCHPAD-REPLAY"
      "governance"
      "Agent work is captured on lanes via scratchpads and survives promotion by replay"
      ["machine.gizmo/gizmos-and-gadgets.wires/projects/operations-hs/"]
      "cog-exam-scratchpad (edd)"
      ["scratchpad-open", "scratchpad-submit"]
      "edd"
  ]

allDecisions :: [Decision]
allDecisions = eddyDecisions ++ peerPlaceholderDecisions

tagEq :: Bool -> String
tagEq ok = if ok then "ok" else "fail"

collectionRootFromHere :: IO FilePath
collectionRootFromHere = do
  cwd <- getCurrentDirectory
  let candidates =
        [ cwd,
          cwd </> "..",
          cwd </> ".." </> "..",
          cwd </> ".." </> ".." </> "..",
          cwd </> ".." </> ".." </> ".." </> "..",
          cwd </> ".." </> ".." </> ".." </> ".." </> ".."
        ]
  found <- filterM looksLikeCollection candidates
  case found of
    (root : _) -> canonicalizePath root
    [] -> canonicalizePath cwd

looksLikeCollection :: FilePath -> IO Bool
looksLikeCollection root = do
  gizmo <- doesDirectoryExist (root </> "llambda-site.gizmo")
  machine <- doesDirectoryExist (root </> "machine.gizmo")
  pure (gizmo && machine)

cogExamInventory :: IO String
cogExamInventory = do
  let total = length allDecisions
      mine = length eddyDecisions
      peers = length peerPlaceholderDecisions
      withCog = length [d | d <- eddyDecisions, not (null (decisionCog d))]
      withGears = length [d | d <- eddyDecisions, not (null (decisionGears d))]
      ok = total >= 10 && mine >= 7 && withCog == mine && withGears == mine
  pure $
    unlines
      [ "cog-exam-inventory: " ++ tagEq ok,
        "decision-count: " ++ show total,
        "eddy-decisions: " ++ show mine,
        "peer-placeholder-decisions: " ++ show peers,
        "eddy-with-cog: " ++ show withCog,
        "eddy-with-gears: " ++ show withGears,
        "inventory-ok: " ++ tagEq ok,
        "workflow: .grok/workflows/llambda-full-examination.rhai",
        "accelerator: forks/accelerators/llambda-site/llambda-builds/llambda-full-verification.json",
        unlines ["decision: " ++ decisionId d ++ " owner=" ++ decisionOwner d ++ " cog=" ++ decisionCog d | d <- allDecisions]
      ]

cogExamSiteGears :: IO String
cogExamSiteGears = do
  root <- collectionRootFromHere
  maturity <- inspectSiteGearbox root
  let gearCount = maturityGearCount maturity
      gearFloor = maturityGearFloor maturity
      gearCountOk = gearCount >= gearFloor
      coherency = maturityCoherenceFailures maturity
      coherencyOk = null coherency
      missing = maturityMissingGears maturity
      mockDetected = gearboxMutationDetected maturity
      inert = gearboxInertGears maturity
      everyGearOk = gearboxEveryGearLoadBearing maturity
      ok = gearCountOk && coherencyOk && null missing && mockDetected && everyGearOk
  pure $
    unlines
      ( [ "cog-exam-site-gears: " ++ tagEq ok,
          "collection-root: " ++ root,
          "site-gear-count: " ++ show gearCount,
          "site-gear-floor: " ++ show gearFloor,
          "site-gear-count-ok: " ++ tagEq gearCountOk,
          "site-gear-coherency: " ++ show (length coherency),
          "site-gear-coherency-ok: " ++ tagEq coherencyOk,
          "site-gears-missing: " ++ show (length missing),
          "site-mock-detected: " ++ tagEq mockDetected,
          "site-gears-inert: " ++ show (length inert),
          "site-every-gear-load-bearing: " ++ tagEq everyGearOk,
          "site-gears-ok: " ++ tagEq ok
        ]
          ++ ["inert-gear: " ++ g | g <- inert]
          ++ ["missing-gear: " ++ g | g <- missing]
          ++ ["coherency-failure: " ++ f | f <- take 12 coherency]
      )

cogExamArtefacts :: IO String
cogExamArtefacts = do
  root <- collectionRootFromHere
  missing <- filterM (fmap not . pathExists root) (nub (concatMap decisionArtefacts eddyDecisions))
  let ok = null missing
  pure $
    unlines
      ( [ "cog-exam-artefacts: " ++ tagEq ok,
          "artefacts-checked: " ++ show (length (nub (concatMap decisionArtefacts eddyDecisions))),
          "artefacts-missing: " ++ show (length missing),
          "artefacts-ok: " ++ tagEq ok
        ]
          ++ ["missing-artefact: " ++ p | p <- missing]
      )

pathExists :: FilePath -> FilePath -> IO Bool
pathExists root relative = do
  let absolute = root </> relative
  isFile <- doesFileExist absolute
  isDir <- doesDirectoryExist absolute
  pure (isFile || isDir)

cogExamShipInputs :: IO String
cogExamShipInputs = do
  root <- collectionRootFromHere
  let requiredFiles =
        ["llambda-site.gizmo" </> "cloudflare.wires" </> "site.proforma"]
      requiredDirs =
        ["assets" </> "site-images" </> "llambda"]
  missingFiles <- filterM (fmap not . doesFileExist . (root </>)) requiredFiles
  missingDirs <- filterM (fmap not . doesDirectoryExist . (root </>)) requiredDirs
  let ok = null missingFiles && null missingDirs
  pure $
    unlines
      ( [ "cog-exam-ship-inputs: " ++ tagEq ok,
          "ship-inputs-ok: " ++ tagEq ok,
          "missing-files: " ++ show (length missingFiles),
          "missing-dirs: " ++ show (length missingDirs)
        ]
          ++ ["missing-file: " ++ p | p <- missingFiles]
          ++ ["missing-dir: " ++ p | p <- missingDirs]
      )

runExamination :: String -> [String] -> IO String
runExamination "cog-exam-inventory" _ = cogExamInventory
runExamination "cog-exam-site-gears" _ = cogExamSiteGears
runExamination "cog-exam-artefacts" _ = cogExamArtefacts
runExamination "cog-exam-ship-inputs" _ = cogExamShipInputs
runExamination option _ =
  pure ("llambda-builds examination: unknown option " ++ option)
