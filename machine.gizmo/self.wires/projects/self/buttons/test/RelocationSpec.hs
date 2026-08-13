module Main where

import Buttons
import Data.List
import System.Exit
import System.FilePath

main :: IO ()
main = do
  generatedRecordContainsNoAbsoluteRoot
  relocatedCheckoutControlsResolution
  absoluteProducerInputIsRejected
  unknownAnchorIsRejected

generatedRecordContainsNoAbsoluteRoot :: IO ()
generatedRecordContainsNoAbsoluteRoot =
  case renderButtonRecord "../../../bin/wires.exe" ["--check", wiresRootAnchor, "sample/package"] of
    Left message -> failTest message
    Right body -> do
      assert (not ("C:\\" `isInfixOf` body)) "rendered record contains a drive-qualified path"
      assert (wiresRootAnchor `isInfixOf` body) "rendered record lost the wires-root anchor"

relocatedCheckoutControlsResolution :: IO ()
relocatedCheckoutControlsResolution = do
  let checkout = "D:\\scratch\\lane"
      buttonPath = checkout </> "machine.gizmo" </> "self.wires" </> "projects" </> "sample" </> "pkg" </> ".buttons" </> "check.button"
      record = ButtonRecord "../../../../../bin/wires.exe" (quoted ["--check", wiresRootAnchor, "sample/pkg"])
      expectedRoot = checkout </> "machine.gizmo" </> "self.wires"
  case resolveButtonRecord buttonPath record of
    Left message -> failTest message
    Right (_, arguments) ->
      assert (normalise expectedRoot `elem` arguments) "wires-root anchor did not follow the relocated checkout"

absoluteProducerInputIsRejected :: IO ()
absoluteProducerInputIsRejected =
  case renderButtonRecord "C:\\frozen\\wires.exe" ["--check", wiresRootAnchor] of
    Left _ -> pure ()
    Right _ -> failTest "absolute endpoint passed producer validation"

unknownAnchorIsRejected :: IO ()
unknownAnchorIsRejected =
  case resolveButtonRecord "D:\\scratch\\machine.gizmo\\self.wires\\projects\\x\\y\\.buttons\\x.button" (ButtonRecord "{{ambient-root}}/tool.exe" "\"--check\"") of
    Left _ -> pure ()
    Right _ -> failTest "unknown anchor passed runtime validation"

quoted :: [String] -> String
quoted = unwords . map (\value -> '"' : value ++ "\"")

assert :: Bool -> String -> IO ()
assert True _ = pure ()
assert False message = failTest message

failTest :: String -> IO a
failTest message = putStrLn ("buttons relocation contract failed: " ++ message) >> exitFailure
