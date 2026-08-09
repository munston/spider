module LlambdaMicron.DecisionLedger where

data Decision = Decision
  { decisionId :: String,
    decisionArtefact :: String,
    decisionCog :: String,
    decisionGears :: [String]
  }
  deriving (Eq, Show)

decisions :: [Decision]
decisions =
  [ Decision "MICRON-COMMAND-SURFACE" "LlambdaMicron.micronCommands" "cog-micron-command-surface" ["micron", "cog"],
    Decision "MICRON-TRUSTED-COLLECTION" "LlambdaMicron.resolveCollection" "cog-micron-collection-layouts" ["micron", "cog"],
    Decision "MICRON-INPROCESS-LIFECYCLE" "LlambdaMicron.dispatch" "cog-micron-gearbox" ["micron", "governance", "runtime", "shipping"],
    Decision "MICRON-TARGETED-BUILD" "LlambdaMicron.runTargetedBuild" "cog-micron-build-dispatch" ["micron", "connector", "runtime", "cog"],
    Decision "COLLECTION-TWO-MODES" "GizmoRuntime.createGizmosRoot" "cog-micron-collection-layouts" ["micron", "runtime", "cog"],
    Decision "MICRON-GEARBOX-MATURITY" "LlambdaMicron.Gearbox" "cog-micron-gearbox" ["micron", "connector", "governance", "runtime", "shipping", "cog", "gearbox"]
  ]

decisionMarker :: Decision -> String
decisionMarker decision = "LLAMBDA-DESIGN:" ++ decisionId decision
