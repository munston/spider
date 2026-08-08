module Robocop.ModuleTransfer.Audit
where

import Robocop.HsText
import Robocop.ModuleTransfer.Build
import Robocop.ModuleTransfer.Types
import Robocop.ReadWriteAndType (fileTextBody, readFileText)
import System.Directory
import System.FilePath

auditTreeReport :: FilePath -> IO String
auditTreeReport root = do
  files <- collectHsFiles root
  let rows = map auditRow files
      over = length (filter (("over-limit" ==) . auditStatus) rows)
  pure
    ( unlines
        ( [ "hs-line-audit-tree:",
            "  root: " ++ root,
            "  files: " ++ show (length rows),
            "  over-limit: " ++ show over,
            "  limit: " ++ show maxHsLines,
            ""
          ]
            ++ map renderAuditRow rows
        )
    )

auditRow :: (FilePath, String) -> (FilePath, Int, String)
auditRow (path, text) = (path, lineCount text, lineStatus (lineCount text))

renderAuditRow :: (FilePath, Int, String) -> String
renderAuditRow (path, n, status) =
  "  " ++ status ++ " " ++ show n ++ " " ++ path

auditStatus :: (FilePath, Int, String) -> String
auditStatus (_, _, status) = status

collectHsFiles :: FilePath -> IO [(FilePath, String)]
collectHsFiles root = go (normalise root)
  where
    go dir = do
      entries <- listDirectory dir
      let sorted = [dir </> name | name <- entries]
      concat <$> mapM walk sorted
    walk path = do
      exists <- doesDirectoryExist path
      if exists
        then go path
        else
          if takeExtension path == ".hs"
            then do
              text <- fileTextBody <$> readFileText path
              pure [(path, text)]
            else pure []