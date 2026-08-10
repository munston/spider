module Robocop.ModuleTransfer.Diff
where

import Robocop.ModuleTransfer.Types
import qualified ReadWriteAndType as RW

renderSemanticPlan :: TransferPlan -> String
renderSemanticPlan plan =
  unlines
    ( [ "--- LS_MODULE_TRANSFER_V1 ---",
        "kind: haskell-binding-transfer",
        "source-file: " ++ planSourceFile plan,
        "source-module: " ++ planSourceModule plan,
        "target-file: " ++ planTargetFile plan,
        "target-module: " ++ planTargetModule plan,
        "action-count: " ++ show (length (planActions plan)),
        "exports: unchanged",
        "imports: unchanged",
        "contract: declarations-only",
        "line-limit: " ++ show maxHsLines
      ]
        ++ map renderAction (planActions plan)
        ++ renderCallSites plan
        ++ ["---"]
    )

renderAction :: TransferAction -> String
renderAction action =
  unlines
    [ "action:",
      "  kind: " ++ show (actionKind action),
      "  symbol: " ++ actionSymbol action,
      "  source: " ++ actionSourceModule action ++ " (" ++ actionSourceFile action ++ ")",
      "  target: " ++ actionTargetModule action ++ " (" ++ actionTargetFile action ++ ")",
      "  lines: " ++ show (actionStartLine action) ++ "-" ++ show (actionEndLine action),
      "  line-count: " ++ show (actionLineCount action)
    ]

renderUnifiedTransferDiff :: TransferPlan -> String
renderUnifiedTransferDiff plan =
  unlines
    [ "LS_MODULE_TRANSFER_DIFF_V1",
      "semantic: LS_MODULE_TRANSFER_V1",
      ""
    ]
    ++ concatMap renderActionDiff (planActions plan)

renderActionDiff :: TransferAction -> String
renderActionDiff action =
  unlines
    ( [ "--- a/" ++ actionSourceFile action,
        "+++ b/" ++ actionTargetFile action,
        "@@ move "
          ++ actionSymbol action
          ++ " "
          ++ show (actionStartLine action)
          ++ ":"
          ++ show (actionEndLine action)
          ++ " @@",
        "semantic-kind: " ++ show (actionKind action),
        "semantic-symbol: " ++ actionSymbol action,
        "semantic-from: " ++ actionSourceModule action,
        "semantic-to: " ++ actionTargetModule action,
        "-from-lines: " ++ show (actionStartLine action) ++ "-" ++ show (actionEndLine action),
        "+to-module: " ++ actionTargetModule action
      ]
        ++ map ("-" ++) (lines (actionText action))
        ++ ["+"]
        ++ map ("+" ++) (lines (actionText action))
        ++ [""]
    )


renderCallSites :: TransferPlan -> [String]
renderCallSites plan =
  [ "call-sites:",
    "  wires-root: " ++ planCallSiteRoot plan,
    "  hits: " ++ show (length sites),
    "  external-hits: " ++ show (length (filter (not . callSiteSource) sites))
  ]
    ++ map renderCallSite sites
  where
    sites = planCallSites plan

renderCallSite :: CallSite -> String
renderCallSite site =
  "  "
    ++ callSiteSymbol site
    ++ " "
    ++ callSiteModule site
    ++ " "
    ++ callSiteFile site
    ++ ":"
    ++ show (callSiteLine site)
    ++ if callSiteSource site then " [source]" else " [external]"
