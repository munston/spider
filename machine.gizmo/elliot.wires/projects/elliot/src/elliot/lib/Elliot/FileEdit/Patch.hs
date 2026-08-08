module Elliot.FileEdit.Patch where

import Robocop.ModuleTransfer.Patch

renderForkUpsertJson :: String -> String -> FilePath -> String -> String
renderForkUpsertJson agent title relPath content =
  unlines
    [ "{",
      "  \"format\": \"LS_FORK_JSON_PATCH_V1\",",
      "  \"agent\": " ++ jsonString agent ++ ",",
      "  \"title\": " ++ jsonString title ++ ",",
      "  \"semantic\": \"LS_HS_FILE_EDIT_V1\",",
      "  \"files\": [",
      "    {\"op\": \"upsert\", \"path\": " ++ jsonString relPath ++ ", \"content\": " ++ jsonString content ++ "}",
      "  ]",
      "}"
    ]