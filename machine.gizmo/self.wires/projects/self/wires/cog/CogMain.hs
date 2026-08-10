module Main where

import Data.List
import System.Directory
import System.Exit
import System.FilePath
import Wires.CabalEmit
import qualified ReadWriteAndType as RW

main :: IO ()
main = do
  testEncodePayloadEscapesColons
  testBuildExeCompileFixture
  testBuildExeUpToDateFixture
  testBuildExeErrorFixture
  testBuildExeGhcWarningFixture
  testBuildExeGhc9AmbiguousFixture
  testGenericFailureDiagnosticTail
  RW.putStrLn "wires cabal-emit contract passed"

fixtureRoot :: FilePath
fixtureRoot = "cog" </> "fixtures" </> "cabal-emit"

testEncodePayloadEscapesColons :: IO ()
testEncodePayloadEscapesColons = do
  let encoded = encodePayload "Warning: detail: more"
  assert "payload escapes colons literally" (encoded == "Warning: detail: more")
  assert "payload round-trip marker" (eventColons encoded)

testBuildExeCompileFixture :: IO ()
testBuildExeCompileFixture =
  runFixture "build-exe-compile" $ \lines expected ->
    let (unclassified, events) = classifyBuildExeSummary lines
     in do
          assert "compile fixture events" (events == expected)
          assert "compile fixture has no unclassified lines" (unclassified == 0)

testBuildExeUpToDateFixture :: IO ()
testBuildExeUpToDateFixture =
  runFixture "build-exe-up-to-date" $ \lines expected ->
    let (unclassified, events) = classifyBuildExeSummary lines
     in do
          assert "up-to-date fixture events" (events == expected)
          assert "up-to-date fixture has no unclassified lines" (unclassified == 0)

testBuildExeErrorFixture :: IO ()
testBuildExeErrorFixture = do
  inputPath <- fixturePath "build-exe-error.in"
  expectedPath <- fixturePath "build-exe-error.events"
  input <- RW.readFileStrict inputPath
  expected <- lines <$> RW.readFileStrict expectedPath
  let tagged = parseTaggedFixture (lines input)
      (unclassified, events) = classifyBuildExeStreams tagged
  assert "error fixture preserves cabal warning payload" (any (== "wires:cabal:warning\tcabal|something: colon in warning text") events)
  assert "error fixture keeps err-cont lines" (any ("wires:cabal:err-cont\t" `isPrefixOf`) events)
  assert "error fixture events" (events == expected)
  assert "error fixture has no unclassified lines" (unclassified == 0)

testBuildExeGhcWarningFixture :: IO ()
testBuildExeGhcWarningFixture =
  runFixture "build-exe-ghc-warning" $ \lines expected ->
    let (unclassified, events) = classifyBuildExeStreams (parseTaggedFixture lines)
     in do
          assert "ghc warning fixture compacts diagnostic" (any (== "wires:cabal:warning\tapp/Main.hs:544:1|GHC-38417|Wmissing-signatures") events)
          assert "ghc warning fixture swallows continuation lines" (not (any ("Top-level binding" `isInfixOf`) events))
          assert "ghc warning fixture events" (events == expected)
          assert "ghc warning fixture has no unclassified lines" (unclassified == 0)

testBuildExeGhc9AmbiguousFixture :: IO ()
testBuildExeGhc9AmbiguousFixture =
  runFixture "build-exe-ghc9-ambiguous" $ \lines expected ->
    let (unclassified, events) = classifyBuildExeStreams (parseTaggedFixture lines)
     in do
          assert "ghc9 ambiguous fixture keeps diagnostic body" (any ("Ambiguous occurrence" `isInfixOf`) events)
          assert "ghc9 ambiguous fixture events" (events == expected)
          assert "ghc9 ambiguous fixture has no unclassified lines" (unclassified == 0)

testGenericFailureDiagnosticTail :: IO ()
testGenericFailureDiagnosticTail = do
  let tagged =
        [ (StdOut, "Preprocessing library for dexter-core-0.1.0.0..."),
          (StdOut, "Building library for dexter-core-0.1.0.0..."),
          (StdOut, "lib/Dexter/AtlasClient.hs:220:18: hidden useful context"),
          (StdOut, "    collect failed branch lost the real diagnostic"),
          (StdErr, "Error: [Cabal-7125]"),
          (StdErr, "Failed to build dexter-core-0.1.0.0.")
        ]
      (_, events) = classifyBuildExeStreams tagged
      visible = [event | event <- events, not ("wires:cabal:noise\t" `isPrefixOf` event)]
      diagTail = failureDiagnosticTailEvents tagged visible [] []
  assert "generic cabal failure emits diagnostic tail" (any ("wires:cabal:diag-tail\tstdout|lib/Dexter/AtlasClient.hs:220:18" `isPrefixOf`) diagTail)
  assert "generic cabal failure includes stderr wrapper after context" (any ("wires:cabal:diag-tail\tstderr|Error: [Cabal-7125]" `isPrefixOf`) diagTail)

runFixture :: String -> ([String] -> [String] -> IO ()) -> IO ()
runFixture stem check = do
  inputPath <- fixturePath (stem ++ ".in")
  expectedPath <- fixturePath (stem ++ ".events")
  inputExists <- doesFileExist inputPath
  expectedExists <- doesFileExist expectedPath
  if not inputExists || not expectedExists
    then fail ("missing fixture files for " ++ stem)
    else do
      input <- RW.readFileStrict inputPath
      expected <- lines <$> RW.readFileStrict expectedPath
      check (lines input) expected

fixturePath :: FilePath -> IO FilePath
fixturePath name = pure (fixtureRoot </> name)

parseTaggedFixture :: [String] -> [(StreamTag, String)]
parseTaggedFixture =
  map $ \line ->
    case line of
      's' : 't' : 'd' : 'e' : 'r' : 'r' : ':' : rest -> (StdErr, rest)
      's' : 't' : 'd' : 'o' : 'u' : 't' : ':' : rest -> (StdOut, rest)
      _ -> (StdOut, line)

eventColons :: String -> Bool
eventColons s = ':' `elem` s

assert :: String -> Bool -> IO ()
assert name ok =
  if ok then pure () else RW.putStrLn ("FAIL: " ++ name) >> exitFailure
