module Gofur.Verification where

import Folders.StageLine
import System.Directory
import System.FilePath
import System.IO
import System.Info
import Garrage.Verification
import qualified ReadWriteAndType as RW

-- | Path to the stage install stamp under the root `.wires-verification`.
wiresStageStampFile :: FilePath -> FilePath -> FilePath -> FilePath
wiresStageStampFile root packageRelative stampName =
  root </> ".wires-verification" </> normalise packageRelative </> stampName

wiresInstallStampFile :: FilePath -> FilePath -> FilePath
wiresInstallStampFile root packageRelative = wiresStageStampFile root packageRelative "install.stamp"

wiresTestStampFile :: FilePath -> FilePath -> FilePath
wiresTestStampFile root packageRelative = wiresStageStampFile root packageRelative "test.stamp"

readWiresStampLine :: FilePath -> IO String
readWiresStampLine path = RW.readFileFirstLine path

-- | Determine whether the recorded Wires install-stage stamp matches the
-- current project fingerprint. This mirrors the idempotency check used by
-- Wires (checks `install.stamp` under `.wires-verification/<package>/`).
isWiresInstallCurrent :: FilePath -> FilePath -> IO Bool
isWiresInstallCurrent root packageRelative = do
  artefactExists <- doesFileExist (installedExePath root packageRelative)
  if not artefactExists
    then return False
    else do
      current <- computeProjectStageFingerprint root packageRelative "install.stamp"
      let stampFile = wiresInstallStampFile root packageRelative
      exists <- doesFileExist stampFile
      if not exists
        then return False
        else do
          recorded <- readWiresStampLine stampFile
          return (recorded == current)

installedExePath :: FilePath -> FilePath -> FilePath
installedExePath root packageRelative =
  let packageName = takeFileName (normalise packageRelative)
      exeName = if os == "mingw32" then packageName <.> "exe" else packageName
   in root </> "bin" </> exeName

-- | Record an arbitrary stage stamp under `.wires-verification/<package>/`.
recordWiresStage :: FilePath -> FilePath -> FilePath -> IO String
recordWiresStage root packageRelative stampName = do
  fingerprint <- computeProjectStageFingerprint root packageRelative stampName
  let stampFile = wiresStageStampFile root packageRelative stampName
  createDirectoryIfMissing True (takeDirectory stampFile)
  RW.writeFileTextAs stampFile (fingerprint ++ "\n")
  return
    ( stageLine
        "gofur"
        [ ("stage", stageKey stampName),
          ("pkg", packageRelative),
          ("fp", fingerprint)
        ]
    )

recordWiresInstallStamp :: FilePath -> FilePath -> IO String
recordWiresInstallStamp root packageRelative = recordWiresStage root packageRelative "install.stamp"

recordWiresTestStamp :: FilePath -> FilePath -> IO String
recordWiresTestStamp root packageRelative = recordWiresStage root packageRelative "test.stamp"
