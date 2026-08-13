module Spock.Generate where

import Control.Monad
import Data.List
import qualified ReadWriteAndType as RW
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
  RW.writeFileTextAs authority (standaloneAuthority name wires)
  RW.writeFileTextAs manifest (sporkManifest contract target authority)
  pure (SporkResult name gizmo authority manifest)

renderStandalone :: FilePath -> FilePath -> String -> IO SporkResult
renderStandalone sourceGizmo outputRoot successor = do
  authority <- findAuthority sourceGizmo
  authorityText <- readFile authority
  unless (authorityStandalone authorityText) (fail "spock: fallback gizmo still has runtime junctions")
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
  rewritten <- readFile destinationAuthority
  RW.writeFileTextAs destinationAuthority (renameAuthority sourceName successor rewritten)
  RW.writeFileTextAs destinationManifest (successorManifest successor sourceGizmo destinationAuthority)
  pure (SporkResult successor destination destinationAuthority destinationManifest)

standaloneAuthority :: String -> FilePath -> String
standaloneAuthority name wires =
  unlines
    [ "gizmo " ++ name,
      "",
      "gadget " ++ name ++ " root=" ++ takeFileName wires ++ " cabal=" ++ takeFileName wires ++ "/projects/cabal.project",
      "expose-bin " ++ name ++ " " ++ name ++ " path=" ++ takeFileName wires ++ "/bin"
    ]

authorityStandalone :: String -> Bool
authorityStandalone text =
  all
    (\row -> not ("use-gizmo " `isPrefixOf` trim row || "junction " `isPrefixOf` trim row))
    (lines text)

sporkManifest :: SporkContract -> RouteSurface -> FilePath -> String
sporkManifest contract surface authority =
  unlines
    [ "format: " ++ formatTag,
      "name: " ++ contractName contract,
      "target: " ++ contractTargetWires contract,
      "fallback: " ++ authority,
      "runtime-junctions: none",
      renderSurface surface
    ]

successorManifest :: String -> FilePath -> FilePath -> String
successorManifest name predecessor authority =
  unlines
    [ "format: " ++ successorTag,
      "name: " ++ name,
      "predecessor: " ++ predecessor,
      "standalone: " ++ authority,
      "runtime-junctions: none"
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

findExtension :: FilePath -> String -> IO [FilePath]
findExtension root extension = do
  entries <- listDirectory root
  pure [root </> entry | entry <- entries, takeExtension entry == extension]

renameAuthority :: String -> String -> String -> String
renameAuthority old new = unlines . map rewrite . lines
  where
    rewrite row
      | trim row == "gizmo " ++ old = "gizmo " ++ new
      | "gadget " ++ old ++ " " `isPrefixOf` row = "gadget " ++ new ++ drop (length old + length "gadget ") row
      | "expose-bin " ++ old ++ " " `isPrefixOf` row = "expose-bin " ++ new ++ drop (length old + length "expose-bin ") row
      | otherwise = row
