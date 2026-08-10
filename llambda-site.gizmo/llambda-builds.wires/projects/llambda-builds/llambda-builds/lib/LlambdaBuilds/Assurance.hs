module LlambdaBuilds.Assurance where

import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import qualified ReadWriteAndType.CommandProcessor as Cmd
runAssurance :: String -> IO String
runAssurance scope = do
  script <- discoverScript
  let args = if scope == "global" then [script] else [script, "--scope", scope]
  (code, out, err) <- Cmd.readProcessWithExitCode "node" args ""
  case code of
    ExitSuccess -> pure (out ++ err)
    ExitFailure value -> fail ("assurance ledger failed with exit " ++ show value ++ "\n" ++ out ++ err)

discoverScript :: IO FilePath
discoverScript = do
  cwd <- getCurrentDirectory
  self <- getExecutablePath
  let relative = "llambda-site.gizmo" </> "llambda-builds.wires" </> "projects" </> "llambda-builds" </> "llambda-builds" </> "cog" </> "gears" </> "assurance-ledger.mjs"
      candidates = [takeDirectory self </> ".." </> "projects" </> "llambda-builds" </> "llambda-builds" </> "cog" </> "gears" </> "assurance-ledger.mjs", cwd </> "cog" </> "gears" </> "assurance-ledger.mjs"]
  found <- firstExisting candidates
  maybe (searchUp cwd relative 14) canonicalizePath found

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = pure Nothing
firstExisting (candidate : rest) = do
  exists <- doesFileExist candidate
  if exists then pure (Just candidate) else firstExisting rest

searchUp :: FilePath -> FilePath -> Int -> IO FilePath
searchUp _ marker 0 = fail ("assurance cog script not found: " ++ marker)
searchUp directory marker remaining = do
  absolute <- makeAbsolute directory
  let candidate = absolute </> marker
  exists <- doesFileExist candidate
  if exists then canonicalizePath candidate else let parent = takeDirectory absolute in if parent == absolute then fail ("assurance cog script not found: " ++ marker) else searchUp parent marker (remaining - 1)
