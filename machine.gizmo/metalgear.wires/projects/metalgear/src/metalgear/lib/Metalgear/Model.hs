module Metalgear.Model where

import System.FilePath

data Evidence = Evidence
  { evidenceGear :: String,
    evidencePath :: FilePath,
    evidenceTokens :: [String]
  }
  deriving (Eq, Show)

data Capability = Capability
  { capabilityName :: String,
    capabilityPurpose :: String,
    capabilityEvidence :: [Evidence]
  }
  deriving (Eq, Show)

recoveryPlan :: [Capability]
recoveryPlan =
  [ Capability "landing" "land patches and preserve parallel replay foundations"
      [ Evidence "forks-lifecycle" operations ["scratchpad-submit", "requireMainAtLatestAmalgamation", "captureReplayQueue"],
        Evidence "lane-queue" parallel ["submissionBlockers", "planQueueBlockers"],
        Evidence "spoons-landing" spoons ["go \"land\"", "runRecoveryTool root \"operations-hs\""]
      ],
    Capability "planning" "plan ordered agent replay queues"
      [ Evidence "accelerator" accelerator ["cellQueuePosition", "queuePredecessorBlockers", "cog-replay-gearbox"],
        Evidence "spoons-planning" spoons ["go \"plan\"", "runRecoveryTool root \"accelerator\""]
      ],
    Capability "installation" "restore a broken installed tool surface without gofur"
      [ Evidence "spoons-restore" recovery ["snapshot", "restore", "copyFile"],
        Evidence "spoons-gear" spoonsGear ["installation", "gofur"]
      ],
    Capability "distribution" "stage the minimal distributable recovery frontend"
      [ Evidence "spoons-distribution" recovery ["stageDistribution", "distributionNames"],
        Evidence "micron" micron ["llambda-micron"]
      ],
    Capability "compartment-recovery" "retain gadget boundaries and scoped tools"
      [ Evidence "gadget-authority" authority ["gadget spoons", "gadget metalgear"],
        Evidence "spoons-surface" surface ["gizmo-runtime", "buttons", "wires"]
      ]
  ]
  where
    operations = "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "projects" </> "operations-hs" </> "src" </> "operations-hs" </> "lib" </> "OperationsHost.hs"
    parallel = "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "projects" </> "operations-hs" </> "src" </> "operations-hs" </> "lib" </> "OperationsHost" </> "Parallel.hs"
    accelerator = "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "projects" </> "accelerator" </> "src" </> "accelerator" </> "lib" </> "Accelerator.hs"
    spoons = "machine.gizmo" </> "spoons.wires" </> "projects" </> "spoons" </> "src" </> "spoons" </> "lib" </> "Spoons.hs"
    recovery = "machine.gizmo" </> "spoons.wires" </> "projects" </> "spoons" </> "src" </> "spoons" </> "lib" </> "Spoons" </> "Recovery.hs"
    spoonsGear = "machine.gizmo" </> "spoons.wires" </> "projects" </> "spoons" </> "src" </> "spoons" </> "lib" </> "Spoons" </> "Gearbox.hs"
    surface = "machine.gizmo" </> "spoons.wires" </> "projects" </> "spoons" </> "src" </> "spoons" </> "lib" </> "Spoons" </> "Surface.hs"
    micron = "llambda-site.gizmo" </> "llambda-micron.wires" </> "projects" </> "llambda-micron" </> "llambda-micron" </> "lib" </> "LlambdaMicron.hs"
    authority = "machine.gizmo" </> "machine.gadgets"
