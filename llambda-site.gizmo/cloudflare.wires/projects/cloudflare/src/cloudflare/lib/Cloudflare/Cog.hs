module Cloudflare.Cog where

import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
runSiteBehaviorCog :: IO String
runSiteBehaviorCog = do
  script <- discoverCogScript
  (code, out, err) <- Cmd.readProcessWithExitCode "node" [script] ""
  case code of
    ExitSuccess -> pure (out ++ err)
    ExitFailure value -> fail ("site behavior gear failed with exit " ++ show value ++ "\n" ++ out ++ err)

discoverCogScript :: IO FilePath
discoverCogScript = do
  self <- getExecutablePath
  cwd <- getCurrentDirectory
  let marker = "llambda-site.gizmo" </> "cloudflare.wires" </> "projects" </> "cloudflare" </> "src" </> "cloudflare" </> "cog" </> "gears" </> "interaction-contract.mjs"
      candidates = [takeDirectory self </> ".." </> "projects" </> "cloudflare" </> "src" </> "cloudflare" </> "cog" </> "gears" </> "interaction-contract.mjs", cwd </> "cog" </> "gears" </> "interaction-contract.mjs"]
  found <- firstExisting candidates
  maybe (searchUp cwd marker 14) canonicalizePath found

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = pure Nothing
firstExisting (candidate : rest) = do
  exists <- doesFileExist candidate
  if exists then pure (Just candidate) else firstExisting rest

searchUp :: FilePath -> FilePath -> Int -> IO FilePath
searchUp _ marker 0 = fail ("site behavior cog script not found: " ++ marker)
searchUp directory marker remaining = do
  absolute <- makeAbsolute directory
  let candidate = absolute </> marker
  exists <- doesFileExist candidate
  if exists then canonicalizePath candidate else let parent = takeDirectory absolute in if parent == absolute then fail ("site behavior cog script not found: " ++ marker) else searchUp parent marker (remaining - 1)
