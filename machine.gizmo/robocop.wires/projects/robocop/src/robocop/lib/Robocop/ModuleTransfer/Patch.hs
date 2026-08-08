module Robocop.ModuleTransfer.Patch where

import Robocop.ModuleTransfer.Apply
import Robocop.ModuleTransfer.Diff
import Robocop.ModuleTransfer.Types
import System.FilePath

renderForkPatchJson :: String -> String -> AppliedTransfer -> String
renderForkPatchJson agent title applied =
  unlines
    [ "{",
      "  \"format\": \"LS_FORK_JSON_PATCH_V1\",",
      "  \"agent\": " ++ jsonString agent ++ ",",
      "  \"title\": " ++ jsonString title ++ ",",
      "  \"semantic\": \"LS_MODULE_TRANSFER_V1\",",
      "  \"semantic-plan\": " ++ jsonString (renderSemanticPlan (appliedPlan applied)) ++ ",",
      "  \"files\": [",
      joinWithCommas
        ( jsonFileEntry (appliedSourcePath applied) (appliedSourceText applied)
            : jsonFileEntry (appliedTargetPath applied) (appliedTargetText applied)
            : [jsonFileEntry path body | (path, body) <- appliedConsumers applied]
        ),
      "  ]",
      "}"
    ]

joinWithCommas :: [String] -> String
joinWithCommas [] = ""
joinWithCommas [x] = x
joinWithCommas (x : xs) = x ++ ",\n" ++ joinWithCommas xs

relativizeApplied :: FilePath -> AppliedTransfer -> Either String AppliedTransfer
relativizeApplied repoRoot applied =
  case (repoRel repoRoot (appliedSourcePath applied), repoRel repoRoot (appliedTargetPath applied)) of
    (Left err, _) -> Left err
    (_, Left err) -> Left err
    (Right sourceRel, Right targetRel) ->
      case mapM (repoRel repoRoot . fst) (appliedConsumers applied) of
        Left err -> Left err
        Right consumerRels ->
          Right
            applied
              { appliedSourcePath = sourceRel,
                appliedTargetPath = targetRel,
                appliedConsumers =
                  zip consumerRels (map snd (appliedConsumers applied))
              }

repoRel :: FilePath -> FilePath -> Either String FilePath
repoRel repoRoot path =
  let root = normalise repoRoot
      candidate = normalise path
      rootSegs = splitDirectories root
      pathSegs = splitDirectories candidate
      relativeSegs = drop (length rootSegs) pathSegs
   in if take (length rootSegs) pathSegs == rootSegs && not (null relativeSegs)
        then Right (joinPath relativeSegs)
        else Left ("module-transfer: path not under repo root: " ++ path)

jsonFileEntry :: FilePath -> String -> String
jsonFileEntry path content =
  replicate 4 ' '
    ++ ( "{"
           ++ "\"op\": \"upsert\", "
           ++ "\"path\": "
           ++ jsonString path
           ++ ", "
           ++ "\"content\": "
           ++ jsonString content
           ++ "}"
       )

jsonString :: String -> String
jsonString s = "\"" ++ concatMap escape s ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape '\t' = "\\t"
    escape c = [c]

patchTitle :: AppliedTransfer -> String
patchTitle applied =
  let plan = appliedPlan applied
      symbols = joinSymbols (map actionSymbol (planActions plan))
   in "module-transfer: "
        ++ symbols
        ++ " "
        ++ planSourceModule plan
        ++ " -> "
        ++ planTargetModule plan

joinSymbols :: [String] -> String
joinSymbols [] = "?"
joinSymbols [x] = x
joinSymbols xs = unwords xs
