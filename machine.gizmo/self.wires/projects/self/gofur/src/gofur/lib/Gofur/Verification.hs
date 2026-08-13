module Gofur.Verification where

import qualified Data.Char as Char
import qualified Data.List as List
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
  -- The artefact name comes from the cabal stanza, exactly as installation
  -- resolves it. Deriving it from the package directory made the check look
  -- for an exe that never exists when the stanza name differs (for example
  -- aws-host/local-connector installs llambda-local-connector.exe), so the
  -- package reinstalled on every run with an identical fingerprint.
  exeBase <- resolveInstalledExeBase root packageRelative
  artefactExists <- doesFileExist (installedExePath root exeBase)
  if not artefactExists
    then return False
    else do
      let stampFile = wiresInstallStampFile root packageRelative
      exists <- doesFileExist stampFile
      if not exists
        then return False
        else do
          current <- computeProjectStageFingerprint root packageRelative "install.stamp"
          recorded <- readWiresStampLine stampFile
          return (recorded == current)

installedExePath :: FilePath -> String -> FilePath
installedExePath root exeBase =
  let exeName = if os == "mingw32" then exeBase <.> "exe" else exeBase
   in root </> "bin" </> exeName

-- | The executable base name a package installs. The stanza name is not always
-- the directory name: a package with a long executable keeps a short `name:`
-- so cabal's dist-newstyle paths stay inside MAX_PATH, so the stanza decides.
resolveInstalledExeBase :: FilePath -> FilePath -> IO String
resolveInstalledExeBase root packageRelative = do
  pkgDir <- findPackageDir root packageRelative
  cabalFiles <- filter (".cabal" `List.isSuffixOf`) <$> listDirectory pkgDir
  case cabalFiles of
    (cabalFile : _) -> do
      cabalText <- RW.readFileStrict (pkgDir </> cabalFile)
      let base = takeBaseName cabalFile
          exeNames = cabalExecutableNames cabalText
      return
        ( if base `elem` exeNames
            then base
            else case exeNames of
              (exeName : _) -> exeName
              [] -> base
        )
    [] -> return (takeFileName (normalise packageRelative))

cabalExecutableNames :: String -> [String]
cabalExecutableNames cabalText =
  [ name
    | line <- lines cabalText,
      Just rest <- [List.stripPrefix "executable " (dropWhile Char.isSpace line)],
      let name = List.dropWhileEnd Char.isSpace (dropWhile Char.isSpace rest),
      not (null name)
  ]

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
