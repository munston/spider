module GizmoRuntime.BinSurface where

import Data.List
import GizmoRuntime.Model

renderBinSurface :: JunctionPlan -> String
renderBinSurface plan = intercalate binSurfaceSep (nub (planBinPaths plan)) ++ "\n"

renderBinPlan :: JunctionPlan -> String
renderBinPlan plan = unlines $ concat
  [ ["consumer: " ++ unGadgetName (gadgetName (planConsumer plan))],
    ["bin-surfaces:"],
    map ("  - " ++) (planBinPaths plan),
    ["missing-programs:"],
    map ("  - " ++) (map unExeName (planMissingBins plan))
  ]

binSurfaceSep :: String
binSurfaceSep = ";"

expectedProgramNames :: String -> [String]
expectedProgramNames name = [name, name ++ ".exe", name ++ ".bat", name ++ ".cmd", name ++ ".sh"]
