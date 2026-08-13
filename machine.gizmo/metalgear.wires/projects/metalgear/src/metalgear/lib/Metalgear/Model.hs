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
      [ Evidence "forks-lifecycle" operations ["scratchpad-submit", "scratchpadSupervise", "stageAcceleratorAcceptances"],
        Evidence "lane-queue" parallel ["submissionBlockers", "planQueueBlockers", "gitRawMaybe"],
        Evidence "durable-supervisor" supervisor ["LS_SCRATCHPAD_SUPERVISOR_JOB_V1", "tryWithTargetLock", "recordFailure"],
        Evidence "spoons-landing" spoons ["go \"land\"", "runSporkFallback root \"landing\""]
      ],
    Capability "planning" "plan ordered agent replay queues"
      [ Evidence "accelerator" accelerator ["cellQueuePosition", "queuePredecessorBlockers", "requireOptions", "cogReplayOrder"],
        Evidence "spoons-planning" spoons ["go \"plan\"", "runSporkFallback root \"planning\""]
      ],
    Capability "installation" "restore a broken installed tool surface without gofur"
      [ Evidence "spoons-restore" recovery ["snapshot", "restore", "atomicRecoveryCog"],
        Evidence "recovery-transaction" recoveryTransaction ["replaceFiles", "replaceDirectoryFromFiles", "rollbackInstalled"],
        Evidence "spoons-gear" spoonsGear ["installation", "gofur"]
      ],
    Capability "distribution" "stage the minimal distributable recovery frontend"
      [ Evidence "spoons-distribution" recovery ["stageDistribution", "distributionNames"],
        Evidence "micron" micron ["llambda-micron"]
      ],
    Capability "compartment-recovery" "retain gadget boundaries and scoped tools"
      [ Evidence "gadget-authority" authority ["gadget spoons", "gadget metalgear"],
        Evidence "spoons-surface" surface ["gizmo-runtime", "buttons", "wires"]
      ],
    Capability "spork-dualism" "maintain a target and its fallback as independently executable routes"
      [ Evidence "spork-model" surface ["data Spork", "sporkTargetTool", "sporkFallbackGear"],
        Evidence "spork-runtime" recovery ["runSporkTarget", "runSporkFallback", "fallbackSurvivesMissingTargets"],
        Evidence "spork-cog" metalgear ["cog-metalgear-sporks", "probeSpork"]
      ]
  ]
  where
    operations = "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "projects" </> "operations-hs" </> "src" </> "operations-hs" </> "lib" </> "OperationsHost.hs"
    parallel = "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "projects" </> "operations-hs" </> "src" </> "operations-hs" </> "lib" </> "OperationsHost" </> "Parallel.hs"
    supervisor = "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "projects" </> "operations-hs" </> "src" </> "operations-hs" </> "lib" </> "OperationsHost" </> "QueueSupervisor.hs"
    accelerator = "machine.gizmo" </> "gizmos-and-gadgets.wires" </> "projects" </> "accelerator" </> "src" </> "accelerator" </> "lib" </> "Accelerator.hs"
    spoons = "machine.gizmo" </> "spoons.wires" </> "projects" </> "spoons" </> "src" </> "spoons" </> "lib" </> "Spoons.hs"
    recovery = "machine.gizmo" </> "spoons.wires" </> "projects" </> "spoons" </> "src" </> "spoons" </> "lib" </> "Spoons" </> "Recovery.hs"
    recoveryTransaction = "machine.gizmo" </> "spoons.wires" </> "projects" </> "spoons" </> "src" </> "spoons" </> "lib" </> "Spoons" </> "RecoveryTransaction.hs"
    spoonsGear = "machine.gizmo" </> "spoons.wires" </> "projects" </> "spoons" </> "src" </> "spoons" </> "lib" </> "Spoons" </> "Gearbox.hs"
    surface = "machine.gizmo" </> "spoons.wires" </> "projects" </> "spoons" </> "src" </> "spoons" </> "lib" </> "Spoons" </> "Surface.hs"
    metalgear = "machine.gizmo" </> "metalgear.wires" </> "projects" </> "metalgear" </> "src" </> "metalgear" </> "lib" </> "Metalgear.hs"
    micron = "llambda-site.gizmo" </> "llambda-micron.wires" </> "projects" </> "llambda-micron" </> "llambda-micron" </> "lib" </> "LlambdaMicron.hs"
    authority = "machine.gizmo" </> "machine.gadgets"
