module Spock.Cog where

import Control.Exception
import Data.List
import qualified ReadWriteAndType as RW
import Spock.Generate
import Spock.Model
import System.Directory
import System.FilePath

cogForge :: IO String
cogForge = RW.withTempDirectory "spock-forge-" $ \root -> do
  let target = root </> "target.wires"
      fallback = root </> "fallback.wires"
      output = root </> "out"
  fixture target ["alpha", "beta"]
  fixture fallback ["alpha", "beta"]
  result <- forgeSpork (SporkContract "safe" target fallback output)
  authority <- readFile (resultAuthority result)
  manifest <- readFile (resultManifest result)
  pure $
    if authorityStandalone authority && formatTag `isInfixOf` manifest && resultFallbackGizmo result /= target
      then "cog-spock-forge: ok"
      else "cog-spock-forge: failed"

cogStandalone :: IO String
cogStandalone = RW.withTempDirectory "spock-standalone-" $ \root -> do
  let target = root </> "target.wires"
      fallback = root </> "fallback.wires"
  fixture target ["alpha"]
  fixture fallback ["alpha"]
  forged <- forgeSpork (SporkContract "first" target fallback (root </> "paired"))
  successor <- renderStandalone (resultFallbackGizmo forged) (root </> "next") "second"
  authority <- readFile (resultAuthority successor)
  manifest <- readFile (resultManifest successor)
  pure $
    if authorityStandalone authority && successorTag `isInfixOf` manifest && "predecessor:" `isInfixOf` manifest
      then "cog-spock-standalone: ok"
      else "cog-spock-standalone: failed"

cogRejectDrift :: IO String
cogRejectDrift = RW.withTempDirectory "spock-drift-" $ \root -> do
  let target = root </> "target.wires"
      fallback = root </> "fallback.wires"
  fixture target ["alpha"]
  fixture fallback ["different"]
  result <- try (forgeSpork (SporkContract "unsafe" target fallback (root </> "out"))) :: IO (Either IOException SporkResult)
  pure $
    case result of
      Left _ -> "cog-spock-reject-drift: ok"
      Right _ -> "cog-spock-reject-drift: failed"

fixture :: FilePath -> [String] -> IO ()
fixture wires routes = do
  let package = wires </> "projects" </> "sample"
      lib = package </> "lib"
  createDirectoryIfMissing True lib
  RW.writeFileTextAs (wires </> "projects" </> "cabal.project") "packages:\n  sample\n"
  RW.writeFileTextAs (package </> "package.nut") "name: sample\ndepends:\nexposes:\n  Sample\ngo-is: Sample.go\n"
  RW.writeFileTextAs (package </> "package.cog") "test-suite: sample-cog\ntype: exitcode-stdio-1.0\nmain-is: CogMain.hs\nsource-dirs:\n  cog\ndepends:\n  sample\n"
  RW.writeFileTextAs (lib </> "Sample.hs") (moduleText routes)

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
