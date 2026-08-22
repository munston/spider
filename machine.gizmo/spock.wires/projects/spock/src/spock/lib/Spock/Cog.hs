module Spock.Cog where

import Control.Exception
import Data.List
import Spock.Generate
import Spock.Model
import Spock.Remodularize hiding (readStrict)
import System.Directory
import System.FilePath
import System.IO

cogForge :: IO String
cogForge = withScratch "spock-forge-" $ \root -> do
  let target = root </> "target.wires"
      fallback = root </> "fallback.wires"
      output = root </> "out"
  fixture target ["alpha", "beta"]
  fixture fallback ["alpha", "beta"]
  result <- forgeSpork (SporkContract "safe" target fallback output)
  authority <- readStrict (resultAuthority result)
  manifest <- readStrict (resultManifest result)
  pure $
    if separatedFrom target authority && "paired-target-junction: absent" `isInfixOf` manifest && "other-junctions: permitted-and-preserved" `isInfixOf` manifest && resultFallbackGizmo result /= target
      then "cog-spock-forge: ok"
      else "cog-spock-forge: failed"

cogStandalone :: IO String
cogStandalone = withScratch "spock-standalone-" $ \root -> do
  let source = root </> "original.gizmo"
      authority = source </> "original.gadgets"
      wires = source </> "original.wires"
  fixture wires ["alpha"]
  createDirectoryIfMissing True source
  writeFile authority (junctionFixture wires)
  forged <- forgeGizmoVerbatim (GizmoContract "first" source (root </> "paired"))
  successor <- renderStandalone (resultFallbackGizmo forged) (root </> "next") "second"
  successorAuthority <- readStrict (resultAuthority successor)
  manifest <- readStrict (resultManifest successor)
  pure $
    if separatedFrom (resultFallbackGizmo forged) successorAuthority
        && "use-gizmo shared shared.gizmo/shared.gadgets" `isInfixOf` successorAuthority
        && "junction second shared libs=shared" `isInfixOf` successorAuthority
        && "paired-target-junction: absent" `isInfixOf` manifest
        && "other-junctions: preserved" `isInfixOf` manifest
      then "cog-spock-standalone: ok"
      else "cog-spock-standalone: failed"

cogRejectDrift :: IO String
cogRejectDrift = withScratch "spock-drift-" $ \root -> do
  let target = root </> "target.wires"
      fallback = root </> "fallback.wires"
  fixture target ["alpha"]
  fixture fallback ["different"]
  result <- try (forgeSpork (SporkContract "unsafe" target fallback (root </> "out"))) :: IO (Either IOException SporkResult)
  pure $
    case result of
      Left _ -> "cog-spock-reject-drift: ok"
      Right _ -> "cog-spock-reject-drift: failed"

cogRejectGoIsDrift :: IO String
cogRejectGoIsDrift = withScratch "spock-go-is-drift-" $ \root -> do
  let target = root </> "target.wires"
      fallback = root </> "fallback.wires"
  fixtureWithGoIs target "Sample.go" ["alpha"]
  fixtureWithGoIs fallback "Different.go" ["alpha"]
  result <- try (forgeSpork (SporkContract "unsafe-go-is" target fallback (root </> "out"))) :: IO (Either IOException SporkResult)
  pure $
    case result of
      Left _ -> "cog-spock-reject-go-is-drift: ok"
      Right _ -> "cog-spock-reject-go-is-drift: failed"

cogRouteFormatting :: IO String
cogRouteFormatting = withScratch "spock-route-format-" $ \root -> do
  let target = root </> "target.wires"
      fallback = root </> "fallback.wires"
  fixture target ["alpha"]
  fixture fallback ["alpha"]
  let source = fallback </> "projects" </> "sample" </> "lib" </> "Sample.hs"
  body <- readStrict source
  writeFile source (replace "routeOption = \"alpha\"" "routeOption\n      =\n        \"alpha\"" body)
  result <- try (forgeSpork (SporkContract "format-safe" target fallback (root </> "out"))) :: IO (Either IOException SporkResult)
  pure (either (const "cog-spock-route-formatting: failed") (const "cog-spock-route-formatting: ok") result)

cogRemodularize :: IO String
cogRemodularize = withScratch "spock-remod-" $ \root -> do
  let source = root </> "God.hs"
      output = root </> "out"
      host = root </> "host.gadgets"
  writeFile source godModule
  writeFile host "gizmo host\n\ngadget host root=host.wires\n"
  result <-
    remodularize
      RemodularizeContract
        { remSourceFile = source,
          remTargetModule = "Peel.Helpers",
          remOutputRoot = output,
          remGadgetName = "peel",
          remSelectors = ["helperA"],
          remHostAuthority = Just host,
          remHostGadget = Just "host"
        }
  peeled <- readStrict (remResultModule result)
  god <- readStrict source
  authority <- readStrict (remResultAuthority result)
  manifest <- readStrict (remResultManifest result)
  hostAfter <- readStrict host
  let ok =
        "helperA :: Int" `isInfixOf` peeled
          && not ("helperA :: Int" `isInfixOf` god)
          && "helperB :: Int" `isInfixOf` god
          && "import Peel.Helpers" `isInfixOf` god
          && "gadget peel" `isInfixOf` authority
          && "expose-lib peel" `isInfixOf` authority
          && remodularizeTag `isInfixOf` manifest
          && "extracted-gadget:" `isInfixOf` manifest
          && "host-junction:" `isInfixOf` manifest
          && "use-gizmo peel" `isInfixOf` hostAfter
          && "junction host peel libs=peel" `isInfixOf` hostAfter
          && "helperA" `elem` remResultMoved result
  pure (if ok then "cog-spock-remodularize: ok" else "cog-spock-remodularize: failed")

cogRejectRemodularize :: IO String
cogRejectRemodularize = withScratch "spock-remod-reject-" $ \root -> do
  missing <- try (remodularize (contract root "missing.hs" "peel")) :: IO (Either IOException RemodularizeResult)
  writeFile (root </> "God.hs") godModule
  createDirectoryIfMissing True (root </> "out" </> "peel.gizmo")
  existing <- try (remodularize (contract root (root </> "God.hs") "peel")) :: IO (Either IOException RemodularizeResult)
  badName <- try (remodularize (contract root (root </> "God.hs") "Peel")) :: IO (Either IOException RemodularizeResult)
  pure $
    if all isLeft [missing, existing, badName]
      then "cog-spock-reject-remodularize: ok"
      else "cog-spock-reject-remodularize: failed"
  where
    contract root source name =
      RemodularizeContract source "Peel.Helpers" (root </> "out") name ["helperA"] Nothing Nothing
    isLeft (Left _) = True
    isLeft (Right _) = False

godModule :: String
godModule =
  unlines
    [ "module God where",
      "",
      "helperA :: Int",
      "helperA = 1",
      "",
      "helperB :: Int",
      "helperB = helperA + 1",
      "",
      "go :: String -> [String] -> IO String",
      "go option _ = pure option"
    ]

cogRejectManifest :: IO String
cogRejectManifest = withScratch "spock-manifest-" $ \root -> do
  let source = root </> "original.gizmo"
      authority = source </> "original.gadgets"
      wires = source </> "original.wires"
  fixture wires ["alpha"]
  createDirectoryIfMissing True source
  writeFile authority (junctionFixture wires)
  forged <- forgeGizmoVerbatim (GizmoContract "first" source (root </> "paired"))
  writeFile (resultManifest forged) "format: LS_SPOCK_SUCCESSOR_V1\nname: first\n"
  result <- try (renderStandalone (resultFallbackGizmo forged) (root </> "next") "second") :: IO (Either IOException SporkResult)
  pure (if either (const True) (const False) result then "cog-spock-reject-manifest: ok" else "cog-spock-reject-manifest: failed")

junctionFixture :: FilePath -> String
junctionFixture wires =
  unlines
    [ "gizmo original",
      "use-gizmo shared shared.gizmo/shared.gadgets",
      "gadget original root=" ++ takeFileName wires ++ " cabal=" ++ takeFileName wires ++ "/projects/cabal.project",
      "expose-bin original original path=" ++ takeFileName wires ++ "/bin",
      "junction original shared libs=shared"
    ]

fixture :: FilePath -> [String] -> IO ()
fixture wires = fixtureWithGoIs wires "Sample.go"

fixtureWithGoIs :: FilePath -> String -> [String] -> IO ()
fixtureWithGoIs wires goIs routes = do
  let package = wires </> "projects" </> "sample"
      lib = package </> "lib"
  createDirectoryIfMissing True lib
  writeFile (wires </> "projects" </> "cabal.project") "packages:\n  sample\n"
  writeFile (package </> "package.nut") ("name: sample\ndepends:\nexposes:\n  Sample\ngo-is: " ++ goIs ++ "\n")
  writeFile (package </> "package.cog") "test-suite: sample-cog\ntype: exitcode-stdio-1.0\nmain-is: CogMain.hs\nsource-dirs:\n  cog\ndepends:\n  sample\n"
  writeFile (lib </> "Sample.hs") (moduleText routes)

withScratch :: String -> (FilePath -> IO a) -> IO a
withScratch prefix action = bracket acquire removePathForcibly action
  where
    acquire = do
      temporary <- getTemporaryDirectory
      (path, fileHandle) <- openTempFile temporary prefix
      hClose fileHandle
      removeFile path
      createDirectory path
      pure path

moduleText :: [String] -> String
moduleText routes =
  unlines
    ( [ "module Sample where",
        "",
        "data VerifiedRoute = VerifiedRoute { routeOption :: String }",
        "",
        "verifiedRoutes :: [VerifiedRoute]",
        "verifiedRoutes ="
      ]
        ++ [prefix index ++ "VerifiedRoute { routeOption = \"" ++ route ++ "\" }" | (index, route) <- zip [0 :: Int ..] routes]
        ++ ["  ]", "", "go :: String -> [String] -> IO String", "go option _ = pure option"]
    )
  where
    prefix 0 = "  [ "
    prefix _ = "  , "

replace :: String -> String -> String -> String
replace old new source =
  case findIndex (isPrefixOf old) (tails source) of
    Nothing -> source
    Just index -> take index source ++ new ++ drop (index + length old) source