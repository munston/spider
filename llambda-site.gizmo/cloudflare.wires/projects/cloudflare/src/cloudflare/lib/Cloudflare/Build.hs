module Cloudflare.Build where

import System.Directory
import System.FilePath

import Cloudflare.Process

runCmd :: FilePath -> [String] -> IO CommandResult
runCmd workingDirectory args =
  runCommandIn workingDirectory "cmd" ("/c" : args)

runNpmInstallAndBuildIfNeeded :: FilePath -> IO (Either String ())
runNpmInstallAndBuildIfNeeded workingDirectory = do
  hasPackageJson <- doesFileExist (workingDirectory </> "package.json")
  if not hasPackageJson
    then pure (Right ())
    else do
      hasLock <- doesFileExist (workingDirectory </> "package-lock.json")
      installResult <-
        if hasLock
          then runCmd workingDirectory ["C:\\Program Files\\nodejs\\npm.cmd", "ci"]
          else runCmd workingDirectory ["C:\\Program Files\\nodejs\\npm.cmd", "install"]

      if not (commandSucceeded installResult)
        then pure (Left (renderCommandResult installResult))
        else do
          buildResult <- runCmd workingDirectory ["C:\\Program Files\\nodejs\\npm.cmd", "run", "build"]
          if commandSucceeded buildResult
            then pure (Right ())
            else pure (Left (renderCommandResult buildResult))

findDeployDirectory :: FilePath -> IO (Either String FilePath)
findDeployDirectory workingDirectory = do
  distExists <- doesDirectoryExist (workingDirectory </> "dist")
  buildExists <- doesDirectoryExist (workingDirectory </> "build")
  outExists <- doesDirectoryExist (workingDirectory </> "out")
  publicExists <- doesDirectoryExist (workingDirectory </> "public")

  pure $
    if distExists then Right "dist"
    else if buildExists then Right "build"
    else if outExists then Right "out"
    else if publicExists then Right "public"
    else Left "No deployable directory found. Expected one of: dist, build, out, public."
