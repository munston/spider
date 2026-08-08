module Elliot.FileEdit.Diff where



renderUnifiedFileDiff :: FilePath -> String -> String -> String
renderUnifiedFileDiff path oldText newText =
  unlines
    ( [ "LS_HS_FILE_DIFF_V1",
        "file: " ++ path,
        "--- a/" ++ path,
        "+++ b/" ++ path
      ]
        ++ bodyLines (lines oldText) (lines newText)
    )

renderUnifiedDiffBody :: FilePath -> String -> String -> String
renderUnifiedDiffBody path oldText newText =
  unlines
    ( ("--- a/" ++ path)
        : ("+++ b/" ++ path)
        : bodyLines (lines oldText) (lines newText)
    )

bodyLines :: [String] -> [String] -> [String]
bodyLines oldLines newLines =
  if oldLines == newLines
    then ["(no changes)"]
    else diffHunks oldLines newLines

diffHunks :: [String] -> [String] -> [String]
diffHunks oldLines newLines =
  let (prefix, oldRest, newRest) = stripCommonPrefix oldLines newLines
      (oldMid, newMid, _) = stripCommonSuffix oldRest newRest
      oldStart = length prefix + 1
      oldCount = max 1 (length oldMid)
      newCount = max 1 (length newMid)
   in [ "@@ -" ++ show oldStart ++ "," ++ show oldCount ++ " +" ++ show oldStart ++ "," ++ show newCount ++ " @@"
      ]
        ++ map ("-" ++) oldMid
        ++ map ("+" ++) newMid

stripCommonPrefix :: [String] -> [String] -> ([String], [String], [String])
stripCommonPrefix old new = go [] old new
  where
    go acc (o : os) (n : ns)
      | o == n = go (acc ++ [o]) os ns
    go acc os ns = (acc, os, ns)

stripCommonSuffix :: [String] -> [String] -> ([String], [String], [String])
stripCommonSuffix old new =
  let revOld = reverse old
      revNew = reverse new
      (prefix, revOldRest, revNewRest) = stripCommonPrefix revOld revNew
   in (reverse revOldRest, reverse revNewRest, reverse prefix)