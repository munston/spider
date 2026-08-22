-- | Peel helpers out of a god module into a new gadget gizmo.
--
-- Forge copies a whole wires tree. This route is the missing inverse: named
-- bindings leave the source module, land in a fresh gadget, and the source
-- imports them so existing callers keep compiling. Host authority is updated
-- only when --host-authority/--host-gadget are given; otherwise the junction
-- fragment is written beside the new gadget for a later landing.
module Spock.Remodularize where

import Control.Monad
import Data.Char
import Data.List
import Robocop.ModuleTransfer
import Spock.Model
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

remodularize :: RemodularizeContract -> IO RemodularizeResult
remodularize contract = do
  unless (validGadgetName (remGadgetName contract)) $
    fail ("spock: invalid gadget name: " ++ remGadgetName contract)
  unless (validModuleName (remTargetModule contract)) $
    fail ("spock: invalid target module: " ++ remTargetModule contract)
  when (null (remSelectors contract)) $
    fail "spock: remodularize needs at least one selector"
  sourceExists <- doesFileExist (remSourceFile contract)
  unless sourceExists $
    fail ("spock: source module not found: " ++ remSourceFile contract)
  let name = remGadgetName contract
      gizmo = remOutputRoot contract </> name ++ ".gizmo"
      wires = gizmo </> name ++ ".wires"
      package = wires </> "projects" </> name
      authority = gizmo </> name ++ ".gadgets"
      manifest = gizmo </> name ++ ".spork"
      targetPath = package </> "lib" </> moduleToPath (remTargetModule contract)
  exists <- doesPathExist gizmo
  when exists (fail ("spock: output already exists: " ++ gizmo))
  sourceText <- readStrict (remSourceFile contract)
  case applyBindingTexts (remSourceFile contract) targetPath sourceText "" (remTargetModule contract) (remSelectors contract) of
    Left err -> fail ("spock: " ++ err)
    Right (sourceAfter, targetAfter, moved) -> do
      createDirectoryIfMissing True (takeDirectory targetPath)
      createDirectoryIfMissing True (takeDirectory authority)
      RW.writeFileTextAs targetPath (withGo (remTargetModule contract) targetAfter)
      RW.writeFileTextAs (remSourceFile contract) (ensureImport (remTargetModule contract) sourceAfter)
      writeSkeleton name wires package (remTargetModule contract)
      RW.writeFileTextAs authority (gadgetAuthority name wires)
      let fragment = hostJunctionFragment name authority (remHostGadget contract)
      RW.writeFileTextAs (gizmo </> "host-junction.fragment") fragment
      maybe (pure ()) (applyHostJunction fragment) (remHostAuthority contract)
      RW.writeFileTextAs manifest (remodularizeManifest contract gizmo authority targetPath moved fragment)
      pure
        ( RemodularizeResult
            { remResultName = name,
              remResultGizmo = gizmo,
              remResultAuthority = authority,
              remResultManifest = manifest,
              remResultModule = targetPath,
              remResultMoved = moved
            }
        )

writeSkeleton :: String -> FilePath -> FilePath -> String -> IO ()
writeSkeleton name wires package targetModule = do
  createDirectoryIfMissing True package
  RW.writeFileTextAs (wires </> "projects" </> "cabal.project") ("packages:\n  " ++ name ++ "\n")
  RW.writeFileTextAs (package </> "package.nut") (packageNut name targetModule)
  RW.writeFileTextAs (package </> name ++ ".cabal") (packageCabal name targetModule)

gadgetAuthority :: String -> FilePath -> String
gadgetAuthority name wires =
  unlines
    [ "gizmo " ++ name,
      "",
      "gadget " ++ name ++ " root=" ++ takeFileName wires ++ " cabal=" ++ takeFileName wires ++ "/projects/cabal.project",
      "expose-lib " ++ name ++ " " ++ name ++ " path=" ++ takeFileName wires ++ "/projects/" ++ name,
      "junction " ++ name ++ " machine:self libs=read-write-and-type"
    ]

hostJunctionFragment :: String -> FilePath -> Maybe String -> String
hostJunctionFragment name authority hostGadget =
  unlines $
    ["use-gizmo " ++ name ++ " path=" ++ authority]
      ++ maybe [] (\consumer -> ["junction " ++ consumer ++ " " ++ name ++ " libs=" ++ name]) hostGadget

applyHostJunction :: String -> FilePath -> IO ()
applyHostJunction fragment authority = do
  present <- doesFileExist authority
  unless present (fail ("spock: host authority not found: " ++ authority))
  existing <- readStrict authority
  let additions = [line | line <- lines fragment, not (null (trim line)), not (line `elem` map trim (lines existing))]
  unless (null additions) $
    RW.writeFileTextAs authority (existing ++ "\n" ++ unlines additions)

remodularizeManifest :: RemodularizeContract -> FilePath -> FilePath -> FilePath -> [String] -> String -> String
remodularizeManifest contract gizmo authority targetPath moved fragment =
  unlines
    [ "format: " ++ remodularizeTag,
      "name: " ++ remGadgetName contract,
      "source: " ++ remSourceFile contract,
      "extracted-module: " ++ remTargetModule contract,
      "extracted-gadget: " ++ gizmo,
      "authority: " ++ authority,
      "module-path: " ++ targetPath,
      "selectors: " ++ unwords moved,
      "host-junction:",
      fragment
    ]

packageNut :: String -> String -> String
packageNut name targetModule =
  unlines
    [ "name: " ++ name,
      "depends:",
      "  read-write-and-type",
      "exposes:",
      "  " ++ targetModule,
      "go-is: " ++ targetModule ++ ".go"
    ]

packageCabal :: String -> String -> String
packageCabal name targetModule =
  unlines
    [ "cabal-version: 3.0",
      "name: " ++ name,
      "version: 0.1.0.0",
      "library",
      "  exposed-modules: " ++ targetModule,
      "  hs-source-dirs: lib",
      "  build-depends: base >=4.14 && <5, directory, filepath, read-write-and-type",
      "  default-language: Haskell2010"
    ]

ensureImport :: String -> String -> String
ensureImport moduleName body
  | any already (lines body) = body
  | otherwise = unlines (insertImport (lines body) ("import " ++ moduleName))
  where
    already line =
      let trimmed = trim line
       in trimmed == "import " ++ moduleName
            || ("import " ++ moduleName ++ " ") `isPrefixOf` trimmed
            || ("import qualified " ++ moduleName) `isPrefixOf` trimmed

insertImport :: [String] -> String -> [String]
insertImport body line =
  case [index | (index, row) <- zip [0 ..] body, "import " `isPrefixOf` trim row] of
    [] ->
      case [index | (index, row) <- zip [0 ..] body, "module " `isPrefixOf` trim row, "where" `elem` words row] of
        [] -> line : "" : body
        header : _ -> take (header + 1) body ++ [line] ++ drop (header + 1) body
    indices -> take (last indices + 1) body ++ [line] ++ drop (last indices + 1) body

withGo :: String -> String -> String
withGo _ body
  | any ("go ::" `isInfixOf`) (lines body) = body
  | otherwise = body ++ "\ngo :: String -> [String] -> IO String\ngo option _ = pure option\n"

moduleToPath :: String -> FilePath
moduleToPath name = joinPath (splitOnDot name) <.> "hs"

splitOnDot :: String -> [String]
splitOnDot name =
  case break (== '.') name of
    (part, '.' : rest) -> part : splitOnDot rest
    (part, _) -> [part | not (null part)]

validGadgetName :: String -> Bool
validGadgetName (first : rest) =
  isAsciiLower first && all (\c -> isAsciiLower c || isDigit c || c == '-') rest
validGadgetName [] = False

validModuleName :: String -> Bool
validModuleName name =
  let parts = splitOnDot name
   in not (null parts) && all validPart parts
  where
    validPart (first : rest) = isUpper first && all (\c -> isAlphaNum c || c == '_' || c == '\'') rest
    validPart [] = False

readStrict :: FilePath -> IO String
readStrict path = do
  text <- RW.readFileStrict path
  length text `seq` pure text

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace