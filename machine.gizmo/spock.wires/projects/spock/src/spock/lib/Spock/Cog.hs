module Spock.Cog where

import Control.Exception
import Data.List
import Spock.Generate
import Spock.Model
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
fixture wires routes = do
  let package = wires </> "projects" </> "sample"
      lib = package </> "lib"
  createDirectoryIfMissing True lib
  writeFile (wires </> "projects" </> "cabal.project") "packages:\n  sample\n"
  writeFile (package </> "package.nut") "name: sample\ndepends:\nexposes:\n  Sample\ngo-is: Sample.go\n"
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
