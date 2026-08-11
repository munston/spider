module Spoons.Surface where

import System.FilePath

data Tool = Tool
  { toolName :: String,
    toolInstalled :: FilePath,
    toolRecovery :: FilePath
  }
  deriving (Eq, Show)

data Spork = Spork
  { sporkName :: String,
    sporkTargetTool :: String,
    sporkFallbackGear :: String,
    sporkProbeOption :: String,
    sporkExpected :: String
  }
  deriving (Eq, Show)

recoveryTools :: [Tool]
recoveryTools =
  [ Tool "operations-hs" ("machine.gizmo" </> "gizmos-and-gadgets.wires" </> "bin" </> exe "operations-hs") (exe "operations-hs"),
    Tool "accelerator" ("machine.gizmo" </> "gizmos-and-gadgets.wires" </> "bin" </> exe "accelerator") (exe "accelerator"),
    Tool "gizmo-runtime" ("machine.gizmo" </> "gizmos-and-gadgets.wires" </> "bin" </> exe "gizmo-runtime") (exe "gizmo-runtime"),
    Tool "buttons" ("machine.gizmo" </> "self.wires" </> "bin" </> exe "buttons") (exe "buttons"),
    Tool "wires" ("machine.gizmo" </> "self.wires" </> "bin" </> exe "wires") (exe "wires"),
    Tool "garrage" ("machine.gizmo" </> "self.wires" </> "bin" </> exe "garrage") (exe "garrage"),
    Tool "gofur" ("machine.gizmo" </> "self.wires" </> "bin" </> exe "gofur") (exe "gofur"),
    Tool "elliot" ("machine.gizmo" </> "elliot.wires" </> "bin" </> exe "elliot") (exe "elliot"),
    Tool "llambda-micron" ("llambda-site.gizmo" </> "llambda-micron.wires" </> "bin" </> exe "llambda-micron") (exe "llambda-micron")
  ]

sporks :: [Spork]
sporks =
  [ Spork "landing" "operations-hs" "OperationsHost.go" "cog-drift-ignored" "cog-drift-ignored: ok",
    Spork "planning" "accelerator" "Accelerator.go" "--list" "advance"
  ]

distributionNames :: [String]
distributionNames = ["spoons", "metalgear", "llambda-micron"]

exe :: String -> FilePath
exe name = name <.> "exe"
