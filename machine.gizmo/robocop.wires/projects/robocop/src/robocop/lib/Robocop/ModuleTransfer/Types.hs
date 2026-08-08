module Robocop.ModuleTransfer.Types
where

data BindingKind
  = FunctionBinding
  | SignatureBinding
  | TypeDataBinding
  | TypeNewtypeBinding
  | TypeSynonymBinding
  | InstanceBinding
  | OtherBinding
  deriving (Eq, Show)

data BindingSpan = BindingSpan
  { bindingName :: String,
    bindingKind :: BindingKind,
    bindingStartLine :: Int,
    bindingEndLine :: Int,
    bindingText :: String
  }
  deriving (Eq, Show)

data TransferKind
  = MoveBinding
  | CopyBinding
  deriving (Eq, Show)

data TransferAction = TransferAction
  { actionKind :: TransferKind,
    actionSymbol :: String,
    actionSourceModule :: String,
    actionSourceFile :: String,
    actionTargetModule :: String,
    actionTargetFile :: String,
    actionStartLine :: Int,
    actionEndLine :: Int,
    actionLineCount :: Int,
    actionText :: String
  }
  deriving (Eq, Show)

data CallSite = CallSite
  { callSiteSymbol :: String,
    callSiteFile :: FilePath,
    callSiteModule :: String,
    callSiteLine :: Int,
    callSiteText :: String,
    callSiteSource :: Bool
  }
  deriving (Eq, Show)

data TransferPlan = TransferPlan
  { planSourceFile :: FilePath,
    planTargetFile :: FilePath,
    planSourceModule :: String,
    planTargetModule :: String,
    planActions :: [TransferAction],
    -- Imports the target module needs so the moved bindings still compile there.
    -- This is applied, not advisory: a transfer that crosses into another package
    -- carries no context with it, so without these the target cannot build.
    planTargetImports :: [String],
    planCallSites :: [CallSite],
    planCallSiteRoot :: FilePath
  }
  deriving (Eq, Show)

maxHsLines :: Int
maxHsLines = 200
