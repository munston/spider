module Spock.Model where

data SporkContract = SporkContract
  { contractName :: String,
    contractTargetWires :: FilePath,
    contractFallbackWires :: FilePath,
    contractOutputRoot :: FilePath
  }
  deriving (Eq, Show)

data RouteSurface = RouteSurface
  { surfaceGoIs :: [String],
    surfaceCogRoutes :: [String]
  }
  deriving (Eq, Show)

data SporkResult = SporkResult
  { resultName :: String,
    resultFallbackGizmo :: FilePath,
    resultAuthority :: FilePath,
    resultManifest :: FilePath
  }
  deriving (Eq, Show)

formatTag :: String
formatTag = "LS_SPOCK_SPORK_V1"

successorTag :: String
successorTag = "LS_SPOCK_SUCCESSOR_V1"

verbatimFallback :: String -> FilePath -> FilePath -> SporkContract
verbatimFallback name target output = SporkContract name target target output

data GizmoContract = GizmoContract
  { gizmoContractName :: String,
    gizmoContractTarget :: FilePath,
    gizmoContractOutputRoot :: FilePath
  }
  deriving (Eq, Show)
