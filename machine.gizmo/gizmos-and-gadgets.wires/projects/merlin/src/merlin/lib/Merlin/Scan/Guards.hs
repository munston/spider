module Merlin.Scan.Guards where

import Data.Char
import Data.List
import Merlin.Types
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

data GuardSpec = GuardSpec
  { guardLabel :: String,
    guardCandidates :: [FilePath],
    guardRequired :: [String],
    guardActiveToken :: Maybe String
  }

guardSpecs :: [GuardSpec]
guardSpecs =
  [ GuardSpec
      "hsparse"
      hsparseCandidates
      [ "parseHsHeader",
        "headerShieldingErrors",
        "import hiding is not allowed",
        "restricted import list is not allowed",
        "module export shielding is not allowed"
      ]
      (Just "parseHsHeader"),
    GuardSpec
      "installer"
      installerCandidates
      ["wires.exe", "--shielding-contract"]
      (Just "--shielding-contract"),
    GuardSpec
      "shielding-scan"
      shieldingScanCandidates
      [ "checkShieldingScan",
        "parseHsHeader",
        "headerShieldingErrors",
        "--shielding-scan"
      ]
      (Just "checkShieldingScan"),
    GuardSpec
      "wires-contract"
      wiresContractCandidates
      [ "shieldingContractCheck",
        "checkShieldingScan",
        "parseHsHeader",
        "headerShieldingErrors",
        "restricted import list is not allowed",
        "--shielding-contract",
        "--shielding-scan"
      ]
      (Just "shieldingContractCheck")
  ]

hsparseCandidates :: [FilePath]
hsparseCandidates =
  [ "../../../../../../self.wires/projects/self/wires/lib/Wires/HsParse.hs",
    "../../../../../../../machine.gizmo/self.wires/projects/self/wires/lib/Wires/HsParse.hs",
    "../../../../self.wires/projects/self/wires/lib/Wires/HsParse.hs",
    "../../self.wires/projects/self/wires/lib/Wires/HsParse.hs",
    "machine.gizmo/self.wires/projects/self/wires/lib/Wires/HsParse.hs"
  ]

installerCandidates :: [FilePath]
installerCandidates =
  [ "../../../../../../self.wires/installer.bat",
    "../../../../../../../machine.gizmo/self.wires/installer.bat",
    "../../../../self.wires/installer.bat",
    "../../self.wires/installer.bat",
    "machine.gizmo/self.wires/installer.bat"
  ]

directivesCandidates :: [FilePath]
directivesCandidates =
  [ "../../../../../../../ring.gizmo/ring.wires/projects/ring/src/ring/lib/Ring/DirectiveSnippets.hs",
    "../../../../../../../../ring.gizmo/ring.wires/projects/ring/src/ring/lib/Ring/DirectiveSnippets.hs",
    "../../../../ring.gizmo/ring.wires/projects/ring/src/ring/lib/Ring/DirectiveSnippets.hs",
    "../../../ring.gizmo/ring.wires/projects/ring/src/ring/lib/Ring/DirectiveSnippets.hs",
    "ring.gizmo/ring.wires/projects/ring/src/ring/lib/Ring/DirectiveSnippets.hs"
  ]

shieldingScanCandidates :: [FilePath]
shieldingScanCandidates =
  [ "../../../../../../self.wires/projects/self/wires/lib/Wires/ShieldingScan.hs",
    "../../../../../../../machine.gizmo/self.wires/projects/self/wires/lib/Wires/ShieldingScan.hs",
    "../../../../self.wires/projects/self/wires/lib/Wires/ShieldingScan.hs",
    "../../self.wires/projects/self/wires/lib/Wires/ShieldingScan.hs",
    "machine.gizmo/self.wires/projects/self/wires/lib/Wires/ShieldingScan.hs"
  ]

wiresContractCandidates :: [FilePath]
wiresContractCandidates =
  [ "../../../../../../self.wires/projects/self/wires/lib/Wires.hs",
    "../../../../../../../machine.gizmo/self.wires/projects/self/wires/lib/Wires.hs",
    "../../../../self.wires/projects/self/wires/lib/Wires.hs",
    "../../self.wires/projects/self/wires/lib/Wires.hs",
    "machine.gizmo/self.wires/projects/self/wires/lib/Wires.hs"
  ]

guardCanonicalPaths :: IO [(String, FilePath)]
guardCanonicalPaths =
  mapM resolveGuardSpec guardSpecs
  where
    resolveGuardSpec spec = do
      resolved <- resolveFirstExisting (guardCandidates spec)
      pure (guardLabel spec, maybe "" id resolved)

scanGuardBypassLine :: FilePath -> FilePath -> Int -> String -> [Issue]
scanGuardBypassLine root file n line
  | "merlin: allow" `isInfixOf` map toLower line = []
  | otherwise =
      [ Issue (makeRelative root file) n Error "shielding-guard-bypass" line
        | guardBypassLine line
      ]

scanGuardBypassFile :: FilePath -> IO [Issue]
scanGuardBypassFile file = do
  root <- makeAbsolute "."
  text <- RW.readFileStrict file
  let fileLines = lines text
  pure (concat (zipWith (scanGuardBypassLine root file) [1 ..] fileLines))

guardBypassLine :: String -> Bool
guardBypassLine line =
  let lower = map toLower line
      trimmed = trim line
   in any (`isInfixOf` lower) bypassFragments
        || acceptsNoShieldingBypass line
        || commentedShieldingContract line trimmed lower
  where
    bypassFragments =
      [ "proposalcontainsshielding _ = false",
        "headerShieldingErrors _ = []",
        "parsederrors = []",
        "acceptsgovernedfix artifact = true"
      ]

acceptsNoShieldingBypass :: String -> Bool
acceptsNoShieldingBypass line =
  "acceptsNoShielding" `isInfixOf` line
    && any (`isInfixOf` line) ["= True", "=True"]
    && not ("not" `isInfixOf` line)
    && not ("&&" `isInfixOf` line)

commentedShieldingContract :: String -> String -> String -> Bool
commentedShieldingContract line trimmed lower =
  "--shielding-contract" `isInfixOf` line
    && ( "rem " `isPrefixOf` lower
          || "-- " `isPrefixOf` trimmed
          || "#" `isPrefixOf` trimmed
       )

guardPresenceIssues :: IO [Issue]
guardPresenceIssues = fmap concat (mapM guardSpecIssues guardSpecs)

guardSpecIssues :: GuardSpec -> IO [Issue]
guardSpecIssues spec = do
  resolved <- resolveFirstExisting (guardCandidates spec)
  case resolved of
    Nothing ->
      pure
        [ Issue (guardLabel spec) 0 Error "shielding-guard-missing" ("canonical file not found: " ++ guardLabel spec)
        ]
    Just path -> do
      text <- RW.readFileStrict path
      let rel = normalise path
          missingTokens = [token | token <- guardRequired spec, not (token `isInfixOf` text)]
          activeMissing =
            case guardActiveToken spec of
              Nothing -> []
              Just token ->
                if any (activeLine token) (lines text)
                  then []
                  else [token ++ " (no active line)"]
      pure $
        [ Issue rel 0 Error "shielding-guard-missing" ("missing guard token: " ++ token)
          | token <- missingTokens
        ]
          ++ [ Issue rel 0 Error "shielding-guard-missing" ("inactive guard token: " ++ token)
               | token <- activeMissing
             ]
activeLine :: String -> String -> Bool
activeLine token line =
  let trimmed = trim line
      lower = map toLower trimmed
   in token `isInfixOf` line
        && not ("rem " `isPrefixOf` lower)
        && not ("-- " `isPrefixOf` trimmed)
        && not ("#" `isPrefixOf` trimmed)

resolveFirstExisting :: [FilePath] -> IO (Maybe FilePath)
resolveFirstExisting candidates = do
  direct <- go candidates
  case direct of
    Just path -> pure (Just (normalise path))
    Nothing -> searchAncestorsFor candidates 14
  where
    go [] = pure Nothing
    go (path : rest) = do
      absolute <- makeAbsolute path
      exists <- doesFileExist absolute
      if exists then pure (Just absolute) else go rest

searchAncestorsFor :: [FilePath] -> Int -> IO (Maybe FilePath)
searchAncestorsFor _ 0 = pure Nothing
searchAncestorsFor markers n = do
  cwd <- getCurrentDirectory
  searchFrom cwd markers n

searchFrom :: FilePath -> [FilePath] -> Int -> IO (Maybe FilePath)
searchFrom _ _ 0 = pure Nothing
searchFrom dir markers n = do
  absolute <- makeAbsolute dir
  hit <- findExistingUnder absolute markers
  case hit of
    Just path -> pure (Just path)
    Nothing ->
      let parent = takeDirectory absolute
       in if parent == absolute
            then pure Nothing
            else searchFrom parent markers (n - 1)

findExistingUnder :: FilePath -> [FilePath] -> IO (Maybe FilePath)
findExistingUnder root markers = go markers
  where
    go [] = pure Nothing
    go (marker : rest) = do
      let candidate = normalise (root </> marker)
      exists <- doesFileExist candidate
      if exists then pure (Just candidate) else go rest

trim :: String -> String
trim = f . f
  where
    f = reverse . dropWhile isSpace
