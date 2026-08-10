module Elliot.Shielding where

import Data.Char
import Data.List
import Elliot.HsContract
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
shieldingContractRoute :: IO String
shieldingContractRoute = do
  resolved <- resolveWiresExecutable
  case resolved of
    Nothing ->
      pure
        ( unlines
            [ "elliot-shielding-contract: fail",
              "wires: missing"
            ]
        )
    Just wiresExe -> do
      (code, out, err) <- Cmd.readProcessWithExitCode wiresExe ["--shielding-contract"] ""
      let trimmed = shieldingTrim (out ++ err)
      if code == ExitSuccess && all isSpace trimmed
        then
          pure
            ( unlines
                [ "elliot-shielding-contract: ok",
                  "import-shielding: rejected",
                  "export-shielding: rejected",
                  "open-import: accepted",
                  "wires-path: " ++ normalise wiresExe
                ]
            )
        else
          pure
            ( unlines
                [ "elliot-shielding-contract: fail",
                  "wires-output: " ++ trimmed
                ]
            )

shieldingRejectRoute :: IO String
shieldingRejectRoute = do
  let importBad =
        rejectShieldingSource
          "ImportShield.hs"
          "module ImportShield where\nimport Data.List (isInfixOf)\n"
      exportBad =
        rejectShieldingSource
          "ExportShield.hs"
          "module ExportShield (value) where\nvalue = True\n"
      openOk =
        rejectShieldingSource
          "OpenImport.hs"
          "module OpenImport where\nimport Data.List\n"
      importRejected = case importBad of
        Left msg -> "restricted import list is not allowed" `isInfixOf` msg
        Right () -> False
      exportRejected = case exportBad of
        Left msg -> "module export shielding is not allowed" `isInfixOf` msg
        Right () -> False
      openAccepted = case openOk of
        Right () -> True
        Left _ -> False
      ok = importRejected && exportRejected && openAccepted
  pure $
    unlines
      [ "elliot-shielding-reject: " ++ tag ok,
        "import-shielding: " ++ tag importRejected,
        "export-shielding: " ++ tag exportRejected,
        "open-import: " ++ tag openAccepted
      ]
  where
    tag b = if b then "ok" else "fail"

-- | Prefer wires next to machine.gizmo (from elliot.exe or cwd walk-up).
-- Other agent attempted getExecutablePath + 3x takeDirectory only; that failed
-- under gizmo-runtime nesting. Search-up mirrors Merlin.Cog.discoverWiresExe.
resolveWiresExecutable :: IO (Maybe FilePath)
resolveWiresExecutable = do
  fromExe <- do
    exePath <- getExecutablePath
    searchUpForWires (takeDirectory exePath) 16
  case fromExe of
    Just path -> pure (Just path)
    Nothing -> do
      fromCwd <- resolveFirstExistingAbsolute wiresExeCandidates
      case fromCwd of
        Just path -> pure (Just path)
        Nothing -> searchUpForWires "." 16

wiresExeCandidates :: [FilePath]
wiresExeCandidates =
  [ "self.wires/bin/wires.exe",
    "machine.gizmo/self.wires/bin/wires.exe",
    "../self.wires/bin/wires.exe",
    "../../self.wires/bin/wires.exe",
    "../../../self.wires/bin/wires.exe",
    "../../../../self.wires/bin/wires.exe",
    "../../../../../machine.gizmo/self.wires/bin/wires.exe"
  ]

resolveFirstExistingAbsolute :: [FilePath] -> IO (Maybe FilePath)
resolveFirstExistingAbsolute candidates = go candidates
  where
    go [] = pure Nothing
    go (path : rest) = do
      absolute <- makeAbsolute path
      exists <- doesFileExist absolute
      if exists
        then pure (Just (normalise absolute))
        else go rest

searchUpForWires :: FilePath -> Int -> IO (Maybe FilePath)
searchUpForWires _ 0 = pure Nothing
searchUpForWires dir n = do
  absolute <- makeAbsolute dir
  let candidates =
        [ absolute </> "self.wires" </> "bin" </> "wires.exe",
          absolute </> "machine.gizmo" </> "self.wires" </> "bin" </> "wires.exe"
        ]
  found <- resolveFirstExistingAbsolute candidates
  case found of
    Just path -> pure (Just path)
    Nothing ->
      let parent = takeDirectory absolute
       in if parent == absolute
            then pure Nothing
            else searchUpForWires parent (n - 1)

shieldingTrim :: String -> String
shieldingTrim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')
