module OperationsHost.DecisionLedger where

data Decision = Decision
  { decisionId :: String,
    decisionArtefact :: String,
    decisionCog :: String,
    decisionGears :: [String]
  }
  deriving (Eq, Show)

decisions :: [Decision]
decisions =
  [ Decision "GOV-REACHABLE-REFS" "OperationsHost.recoverableContent" "cog-governance-reachability" ["lifecycle", "refs", "contract"],
    Decision "GOV-PATCH-DELETION" "OperationsHost.refreshPatchDeletions" "cog-governance-deletion" ["lifecycle", "contract"],
    Decision "GOV-ACTIVE-WORKFLOWS" "OperationsHost.Parallel.landingViews" "cog-governance-workflows" ["lifecycle", "parallel", "contract"],
    Decision "GOV-STRICT-OPTIONS" "Accelerator.requireOptions" "cog-option-refusal" ["accelerator-options", "contract"],
    Decision "GOV-SCRATCHPAD-EXCLUSIVE" "OperationsHost.refuseExistingScratchpad" "cog-scratchpad-exclusive" ["lifecycle", "contract"],
    Decision "GOV-SCRATCHPAD-UNDERLAY" "OperationsHost.renewOpenScratchpads" "cog-governance-gearbox" ["lifecycle", "contract"],
    Decision "GOV-REPLAY-QUEUE-CALLSIGN" "OperationsHost.captureReplayQueue" "cog-governance-gearbox" ["lifecycle", "queue", "callsign", "contract"],
    Decision "GOV-QUEUE-SUPERVISOR" "OperationsHost.scratchpadSupervise" "cog-governance-gearbox" ["lifecycle", "supervisor", "parallel", "queue", "contract"],
    Decision "GOV-ATOMIC-PLAN-ACCEPTANCE" "OperationsHost.stageAcceleratorAcceptances" "cog-governance-gearbox" ["lifecycle", "parallel", "accelerator-options", "contract"],
    Decision "GOV-AUTHORITATIVE-PLAN" "OperationsHost.Parallel.landingViews" "cog-governance-workflows" ["lifecycle", "parallel", "contract"],
    Decision "GOV-NONMUTATING-DRIFT" "OperationsHost.statusAgainstRef" "cog-governance-gearbox" ["lifecycle", "contract"],
    Decision "GOV-ACCELERATOR-REPLAY-GEARBOX" "Accelerator.Gearbox" "cog-replay-gearbox" ["accelerator-options", "accelerator-gearbox", "lifecycle", "parallel", "queue", "callsign", "contract"],
    Decision "GOV-GEARBOX-MATURITY" "OperationsHost.Gearbox" "cog-governance-gearbox" ["lifecycle", "parallel", "refs", "contract", "accelerator-options", "gearbox"]
  ]

decisionMarker :: Decision -> String
decisionMarker decision = "LLAMBDA-DESIGN:" ++ decisionId decision
