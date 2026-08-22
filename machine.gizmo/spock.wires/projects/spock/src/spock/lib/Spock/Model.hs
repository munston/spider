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

remodularizeTag :: String
remodularizeTag = "LS_SPOCK_REMODULARIZE_V1"

data RemodularizeContract = RemodularizeContract
  { remSourceFile :: FilePath,
    remTargetModule :: String,
    remOutputRoot :: FilePath,
    remGadgetName :: String,
    remSelectors :: [String],
    remHostAuthority :: Maybe FilePath,
    remHostGadget :: Maybe String
  }
  deriving (Eq, Show)

data RemodularizeResult = RemodularizeResult
  { remResultName :: String,
    remResultGizmo :: FilePath,
    remResultAuthority :: FilePath,
    remResultManifest :: FilePath,
    remResultModule :: FilePath,
    remResultMoved :: [String]
  }
  deriving (Eq, Show)