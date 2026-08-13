module Spock.Cog where

import Control.Exception
import Control.Monad
import Data.List
import Spock.Generate
import Spock.Model
import Spock.PatchRecovery
import System.Directory
import System.Exit
import System.FilePath
import System.IO
import System.Process

cogRecoverPatch :: IO String
cogRecoverPatch = withScratch "spock-patch-recovery-" $ \root -> do
  let repository = root </> "repository"
      oldPatch = root </> "old.patch"
      recoveredPatch = root </> "recovered.patch"
  createDirectory repository
  git_ repository ["init", "-q"]
  writeFile (repository </> "shared.txt") "base\n"
  writeFile (repository </> "landed.txt") "base\n"
  commitAll repository "base"
  base <- trim <$> git repository ["rev-parse", "HEAD"]
  writeFile (repository </> "shared.txt") "old-patch\n"
  writeFile (repository </> "landed.txt") "accepted\n"
  writeFile (repository </> "advancing.txt") "new\n"
  git_ repository ["add", "-A"]
  patchBody <- git repository ["diff", "--cached", "--binary", base]
  writeFile oldPatch patchBody
  git_ repository ["reset", "-q", "--hard", base]
  writeFile (repository </> "shared.txt") "current-main\n"
  writeFile (repository </> "landed.txt") "accepted\n"
  commitAll repository "current"
  current <- trim <$> git repository ["rev-parse", "HEAD"]
  result <- recoverPatch repository base oldPatch current recoveredPatch
  recovered <- readStrict recoveredPatch
  pure $
    if recoveryChanged result == ["advancing.txt"]
        && recoveryConflicts result == ["shared.txt"]
        && "advancing.txt" `isInfixOf` recovered
        && not ("landed.txt" `isInfixOf` recovered)
        && not ("old-patch" `isInfixOf` recovered)
      then "cog-spock-recover-patch: ok"
      else "cog-spock-recover-patch: failed"

commitAll :: FilePath -> String -> IO ()
commitAll repository message = do
  git_ repository ["add", "-A"]
  git_ repository ["-c", "user.name=Spock Cog", "-c", "user.email=spock-cog@local", "commit", "-q", "-m", message]

git :: FilePath -> [String] -> IO String
git directory arguments = do
  (status, output, problem) <- readProcessWithExitCode "git" ("-C" : directory : arguments) ""
  case status of
    ExitSuccess -> pure output
    _ -> fail ("spock cog git failed: " ++ problem ++ output)

git_ :: FilePath -> [String] -> IO ()
git_ directory arguments = void (git directory arguments)

trim :: String -> String
trim = dropWhileEnd (`elem` ['\r', '\n', ' ', '\t']) . dropWhile (`elem` ['\r', '\n', ' ', '\t'])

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
