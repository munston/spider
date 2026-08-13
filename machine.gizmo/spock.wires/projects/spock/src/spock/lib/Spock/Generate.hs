module Spock.Generate where

import Control.Exception
import Control.Monad
import Data.List
import Spock.Model
import Spock.Surface
import System.Directory
import System.FilePath

forgeSpork :: SporkContract -> IO SporkResult
forgeSpork contract = do
  target <- inspectSurface (contractTargetWires contract)
  fallback <- inspectSurface (contractFallbackWires contract)
  unless (sameSurface target fallback) (fail "spock: target and fallback go-is cog surfaces differ")
  let name = contractName contract
      gizmo = contractOutputRoot contract </> name ++ ".gizmo"
      wires = gizmo </> name ++ ".wires"
      authority = gizmo </> name ++ ".gadgets"
      manifest = gizmo </> name ++ ".spork"
  exists <- doesPathExist gizmo
  when exists (fail ("spock: output already exists: " ++ gizmo))
  copyTree (contractFallbackWires contract) wires
  writeFile authority (standaloneAuthority name wires)
  writeFile manifest (sporkManifest contract target authority)
  pure (SporkResult name gizmo authority manifest)

renderStandalone :: FilePath -> FilePath -> String -> IO SporkResult
renderStandalone sourceGizmo outputRoot successor = do
  authority <- findAuthority sourceGizmo
  authorityText <- readStrict authority
  manifestPath <- findManifest sourceGizmo
  manifestText <- readStrict manifestPath
  predecessor <- requireManifestValue "target" manifestText
  unless (separatedFrom predecessor authorityText) (fail "spock: fallback still depends on its paired target")
  let destination = outputRoot </> successor ++ ".gizmo"
      destinationAuthority = destination </> successor ++ ".gadgets"
      destinationManifest = destination </> successor ++ ".spork"
      sourceName = takeBaseName sourceGizmo
  exists <- doesPathExist destination
  when exists (fail ("spock: successor already exists: " ++ destination))
  copyTree sourceGizmo destination
  copiedAuthority <- findAuthority destination
  renameFile copiedAuthority destinationAuthority
  copiedManifests <- findExtension destination ".spork"
  mapM_ removeFile copiedManifests
  rewritten <- readStrict destinationAuthority
  writeFile destinationAuthority (renameAuthority sourceName successor rewritten)
  writeFile destinationManifest (successorManifest successor sourceGizmo destinationAuthority)
  pure (SporkResult successor destination destinationAuthority destinationManifest)

forgeGizmoVerbatim :: GizmoContract -> IO SporkResult
forgeGizmoVerbatim contract = do
  _ <- findAuthority (gizmoContractTarget contract)
  let name = gizmoContractName contract
      destination = gizmoContractOutputRoot contract </> name ++ ".gizmo"
      destinationAuthority = destination </> name ++ ".gadgets"
      manifest = destination </> name ++ ".spork"
      sourceName = takeBaseName (gizmoContractTarget contract)
  exists <- doesPathExist destination
  when exists (fail ("spock: output already exists: " ++ destination))
  copyTree (gizmoContractTarget contract) destination
  copiedAuthority <- findAuthority destination
  renameFile copiedAuthority destinationAuthority
  rewritten <- readStrict destinationAuthority
  writeFile destinationAuthority (renameAuthority sourceName name rewritten)
  writeFile manifest (successorManifest name (gizmoContractTarget contract) destinationAuthority)
  pure (SporkResult name destination destinationAuthority manifest)

standaloneAuthority :: String -> FilePath -> String
standaloneAuthority name wires =
  unlines
    [ "gizmo " ++ name,
      "",
      "gadget " ++ name ++ " root=" ++ takeFileName wires ++ " cabal=" ++ takeFileName wires ++ "/projects/cabal.project",
      "expose-bin " ++ name ++ " " ++ name ++ " path=" ++ takeFileName wires ++ "/bin"
    ]

separatedFrom :: FilePath -> String -> Bool
separatedFrom target text = not (null target) && all (not . pairedRow) (lines text)
  where
    targetName = takeBaseName (takeDirectory target)
    targetFile = takeFileName target
    pairedRow row =
      let tokens = words (trim row)
          namesTarget = targetName `elem` tokens || any (targetFile `isInfixOf`) tokens
       in namesTarget && ("use-gizmo" `elem` tokens || "junction" `elem` tokens)

sporkManifest :: SporkContract -> RouteSurface -> FilePath -> String
sporkManifest contract surface authority =
  unlines
    [ "format: " ++ formatTag,
      "name: " ++ contractName contract,
      "target: " ++ contractTargetWires contract,
      "fallback: " ++ authority,
      "paired-target-junction: absent",
      "other-junctions: permitted-and-preserved",
      renderSurface surface
    ]

successorManifest :: String -> FilePath -> FilePath -> String
successorManifest name predecessor authority =
  unlines
    [ "format: " ++ successorTag,
      "name: " ++ name,
      "target: " ++ predecessor,
      "predecessor: " ++ predecessor,
      "separated-authority: " ++ authority,
      "paired-target-junction: absent",
      "other-junctions: preserved"
    ]

copyTree :: FilePath -> FilePath -> IO ()
copyTree source destination = do
  createDirectoryIfMissing True destination
  entries <- listDirectory source
  forM_ entries $ \entry -> unless (ignored entry) $ do
    let from = source </> entry
        into = destination </> entry
    directory <- doesDirectoryExist from
    if directory then copyTree from into else copyFile from into
  where
    ignored name = name `elem` ["dist-newstyle", "bin", ".git", ".build", ".install", ".test"]

findAuthority :: FilePath -> IO FilePath
findAuthority root = do
  matches <- findExtension root ".gadgets"
  case matches of
    [path] -> pure path
    _ -> fail "spock: expected exactly one gizmo authority"

findManifest :: FilePath -> IO FilePath
findManifest root = do
  matches <- findExtension root ".spork"
  case matches of
    [path] -> pure path
    _ -> fail "spock: expected exactly one Spork manifest"

requireManifestValue :: String -> String -> IO String
requireManifestValue key text =
  case [trim (drop (length key + 1) row) | row <- lines text, (key ++ ":") `isPrefixOf` trim row] of
    [value] | not (null value) -> pure value
    [] -> fail ("spock: manifest is missing " ++ key)
    [_] -> fail ("spock: manifest has an empty " ++ key)
    _ -> fail ("spock: manifest repeats " ++ key)

findExtension :: FilePath -> String -> IO [FilePath]
findExtension root extension = do
  entries <- listDirectory root
  pure [root </> entry | entry <- entries, takeExtension entry == extension]

renameAuthority :: String -> String -> String -> String
renameAuthority old new = unlines . map rewrite . lines
  where
    rewrite row =
      case words row of
        ["gizmo", name] | name == old -> "gizmo " ++ new
        command : consumer : rest
          | command `elem` ["gadget", "expose-lib", "expose-bin", "junction"], consumer == old ->
              unwords (command : new : rest)
        _ -> row

readStrict :: FilePath -> IO String
readStrict path = do
  text <- readFile path
  _ <- evaluate (length text)
  pure text
