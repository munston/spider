module GizmoRuntime.Divisions where

import Control.Exception
import Control.Monad
import Data.Char
import Data.List
import Data.Maybe
import qualified Data.Map.Strict as M
import GizmoRuntime.BinSurface
import GizmoRuntime.CabalProject
import GizmoRuntime.Model
import GizmoRuntime.Onepush
import qualified GizmoRuntime.Parser as Parser
import GizmoRuntime.InstallFreshness
import GizmoRuntime.Programs
import System.Directory
import System.Environment
import System.Exit
import System.IO
import System.FilePath
import qualified ReadWriteAndType as RW

data MergeProvenance
  = FoldedFromGizmo String
  | MovedFromGizmo String
  deriving (Eq, Show)

data SplitAssessment = SplitAssessment
  { splitGadgetName :: String,
    splitHostGizmoName :: String,
    splitSourceGizmoDir :: FilePath,
    splitGizmosRoot :: FilePath,
    splitRestoreGizmoDir :: FilePath,
    splitRestoreAuthority :: FilePath,
    splitGadgetLines :: [String],
    splitRemainingLines :: [String],
    splitRequiredImportLines :: [String],
    splitProvenance :: Maybe MergeProvenance,
    splitValid :: Bool,
    splitBlockers :: [String],
    splitNotes :: [String]
  }

splitProvenanceNote :: SplitAssessment -> String
splitProvenanceNote assess =
  case splitProvenance assess of
    Nothing -> "division restore: manual split (no merge provenance recorded)"
    Just (FoldedFromGizmo source) ->
      "division restore: inverse of merge-gizmo fold from " ++ source ++ ".gizmo"
    Just (MovedFromGizmo source) ->
      "division restore: inverse of merge-gadget move from " ++ source ++ ".gizmo"

assessSplitGadget :: FilePath -> String -> IO SplitAssessment
assessSplitGadget file gadget = do
  source <- load file
  validateSimpleName "gadget" gadget
  let sourceGizmoDir = gizmoRoot source
      gizmosRoot = takeDirectory sourceGizmoDir
      hostName = unGizmoName (gizmoName source)
      newGizmoDir = gizmosRoot </> gadget ++ ".gizmo"
      newAuth = newGizmoDir </> gadget ++ ".gadgets"
      gadgetMissing =
        case lookupGadget (GadgetName gadget) source of
          Left _ -> True
          Right _ -> False
      blockers0 =
        if gadgetMissing
          then ["no such gadget in authority: " ++ gadget]
          else []
  sourceText <- RW.readFileStrict file
  let sourceLines = lines sourceText
      (gadgetLines, remainingLines) = partitionGadgetLines gadget sourceLines
      requiredImportLines = splitImportLinesFor gadgetLines sourceLines
      blockers1 =
        if null gadgetLines
          then blockers0 ++ ["no authority lines found for gadget: " ++ gadget]
          else blockers0
      provenance = gadgetProvenance gadget gadgetLines
      (blockers2, notes2) = provenanceChecks gadget provenance hostName (blockers1, [])
      reverseBlockers = map reverseJunctionMessage (reverseJunctionConsumers source gadget)
      blockers3 = blockers2 ++ reverseBlockers
  newExists <- doesDirectoryExist newGizmoDir
  let blockers4
        | gadget == hostName = blockers3 ++ ["refusing to split a gadget whose name matches its gizmo"]
        | newExists = blockers3 ++ ["gizmo already exists: " ++ newGizmoDir]
        | otherwise = blockers3
  sourceNotes <- sourceGizmoNotes gizmosRoot provenance
  pure
    SplitAssessment
      { splitGadgetName = gadget,
        splitHostGizmoName = hostName,
        splitSourceGizmoDir = sourceGizmoDir,
        splitGizmosRoot = gizmosRoot,
        splitRestoreGizmoDir = newGizmoDir,
        splitRestoreAuthority = newAuth,
        splitGadgetLines = gadgetLines,
        splitRemainingLines = remainingLines,
        splitRequiredImportLines = requiredImportLines,
        splitProvenance = provenance,
        splitValid = null blockers4,
        splitBlockers = blockers4,
        splitNotes = notes2 ++ sourceNotes
      }

provenanceChecks :: String -> Maybe MergeProvenance -> String -> ([String], [String]) -> ([String], [String])
provenanceChecks gadget provenance hostName (blockers, notes) =
  case provenance of
    Nothing -> (blockers, notes)
    Just (FoldedFromGizmo source)
      | gadget == source ->
          ( blockers,
            notes
              ++ [ "split recreates dissolved gizmo folder " ++ gadget ++ ".gizmo",
                   "restores use-gizmo " ++ hostName ++ " for junctioned libs and programs"
                 ]
          )
      | otherwise ->
          ( blockers
              ++ [ "merge-gizmo fold provenance expects gadget "
                     ++ source
                     ++ ", not "
                     ++ gadget
                 ],
            notes
          )
    Just (MovedFromGizmo source) ->
      ( blockers,
        notes
          ++ [ "split recreates consumer gizmo " ++ gadget ++ ".gizmo (not full " ++ source ++ ".gizmo)",
               "restores use-gizmo " ++ hostName ++ " for junctioned libs and programs"
             ]
      )

sourceGizmoNotes :: FilePath -> Maybe MergeProvenance -> IO [String]
sourceGizmoNotes gizmosRoot provenance =
  case provenance of
    Nothing -> pure []
    Just (FoldedFromGizmo _) -> pure ["original source gizmo folder was dissolved by merge-gizmo"]
    Just (MovedFromGizmo source) -> do
      let sourceDir = gizmosRoot </> source ++ ".gizmo"
          sourceAuth = sourceDir </> source ++ ".gadgets"
      exists <- doesFileExist sourceAuth
      if exists
        then do
          names <- localAuthorityGadgetNames sourceAuth
          pure
            [ "source gizmo still present: "
                ++ source
                ++ ".gizmo ("
                ++ show (length names)
                ++ " gadget(s) remain there)"
            ]
        else pure ["source gizmo folder absent: " ++ source ++ ".gizmo was removed or never recreated"]

reverseJunctionConsumers :: Gizmo -> String -> [GadgetName]
reverseJunctionConsumers g gadget =
  [ junctionConsumer j
    | j <- gizmoJunctions g,
      unGadgetName (junctionProvider j) == gadget,
      junctionConsumer j /= GadgetName gadget
  ]

reverseJunctionMessage :: GadgetName -> String
reverseJunctionMessage consumer =
  unGadgetName consumer
    ++ " junctions to this gadget as a provider (reverse junction; split not supported)"

gadgetProvenance :: String -> [String] -> Maybe MergeProvenance
gadgetProvenance _gadget authorityLines = foldr pick Nothing authorityLines
  where
    pick line acc = case parseProvenanceLine line of
      Just prov -> Just prov
      Nothing -> acc

parseProvenanceLine :: String -> Maybe MergeProvenance
parseProvenanceLine raw =
  let trimmed = dropWhile (== ' ') raw
   in case () of
        _ | "# division: op=merge-gizmo source=" `isPrefixOf` trimmed ->
              case stripSuffix ".gizmo" (drop (length "# division: op=merge-gizmo source=") trimmed) of
                Just source -> Just (FoldedFromGizmo source)
                Nothing -> Nothing
        _ | "# division: op=merge-gadget source=" `isPrefixOf` trimmed ->
              parseDivisionMoved trimmed
        _ | "# merged from " `isPrefixOf` trimmed ->
              case stripSuffix ".gizmo" (drop (length "# merged from ") trimmed) of
                Just source -> Just (FoldedFromGizmo source)
                Nothing -> Nothing
        _ | "# merged gadget " `isPrefixOf` trimmed ->
              parseMergedGadgetComment trimmed
        _ -> Nothing

parseDivisionMoved :: String -> Maybe MergeProvenance
parseDivisionMoved trimmed =
  case stripPrefix "# division: op=merge-gadget source=" trimmed of
    Nothing -> Nothing
    Just rest ->
      case break (== ' ') rest of
        (sourcePart, _) ->
          case stripSuffix ".gizmo" sourcePart of
            Just source -> Just (MovedFromGizmo source)
            Nothing -> Nothing

parseMergedGadgetComment :: String -> Maybe MergeProvenance
parseMergedGadgetComment trimmed =
  case stripPrefix "# merged gadget " trimmed of
    Nothing -> Nothing
    Just rest ->
      case breakOn " from " rest of
        (_, src) | not (null src) ->
          case stripSuffix ".gizmo" src of
            Just source -> Just (MovedFromGizmo source)
            Nothing -> Nothing
        _ -> Nothing

breakOn :: String -> String -> (String, String)
breakOn needle haystack =
  case findSubstring needle haystack of
    Nothing -> (haystack, "")
    Just idx ->
      let (before, after) = splitAt idx haystack
          rest = drop (length needle) after
       in (before, rest)

findSubstring :: String -> String -> Maybe Int
findSubstring needle haystack = go 0
  where
    go idx
      | idx + length needle > length haystack = Nothing
      | take (length needle) (drop idx haystack) == needle = Just idx
      | otherwise = go (idx + 1)

divisionComment :: String -> String -> Maybe String -> String
divisionComment op source mGadget =
  case mGadget of
    Nothing -> "# division: op=" ++ op ++ " source=" ++ source ++ ".gizmo"
    Just gadget -> "# division: op=" ++ op ++ " source=" ++ source ++ ".gizmo gadget=" ++ gadget

renderDiscoverDivisions ::
  FilePath ->
  String ->
  FilePath ->
  [SplitAssessment] ->
  [SplitAssessment] ->
  String
renderDiscoverDivisions file hostName gizmosRoot restorable other =
  unlines
    ( [ "gizmo divisions for " ++ file ++ ":",
        "host gizmo: " ++ hostName,
        ""
      ]
        ++ if null restorable
          then ["no merge-restorable divisions recorded (no division/merge provenance comments).", ""]
          else
            ("merge-restorable divisions (split inverts a prior junction+merge):" : map renderDivision restorable)
              ++ [""]
        ++ restorationPlan restorable hostName
        ++ if null other
          then []
          else
            [ "other splittable gadgets (no merge provenance; manual split only):",
              ""
            ]
              ++ map renderOtherDivision other
              ++ [""]
    )
  where
    renderDivision assess =
      let gadget = splitGadgetName assess
          status = if splitValid assess then "valid" else "blocked"
          op =
            case splitProvenance assess of
              Just (FoldedFromGizmo source) -> "merge-gizmo fold from " ++ source ++ ".gizmo"
              Just (MovedFromGizmo source) -> "merge-gadget move from " ++ source ++ ".gizmo"
              Nothing -> "unknown"
          cmd = "detach " ++ gadget
       in unlines
            ( [ "  " ++ gadget ++ "  [" ++ status ++ "]  " ++ op,
                "    restore: " ++ takeFileName (splitRestoreGizmoDir assess),
                "    command: " ++ cmd
              ]
                ++ map ("    blocker: " ++) (splitBlockers assess)
                ++ map ("    note: " ++) (splitNotes assess)
                ++ [""]
            )
    renderOtherDivision assess =
      let gadget = splitGadgetName assess
          status = if splitValid assess then "valid" else "blocked"
       in unlines
            ( [ "  " ++ gadget ++ "  [" ++ status ++ "]",
                "    command: detach " ++ gadget
              ]
                ++ map ("    blocker: " ++) (splitBlockers assess)
                ++ [""]
            )
    restorationPlan assesses host =
      case assesses of
        [] -> []
        _ ->
          let folds = [a | a <- assesses, isFoldProvenance (splitProvenance a)]
              moves = [a | a <- assesses, isMoveProvenance (splitProvenance a)]
           in
            [ "restoration plan:",
              ""
            ]
              ++ (if null folds
                    then []
                    else
                      map
                        ( \a ->
                            "  detach "
                              ++ splitGadgetName a
                              ++ "  -> restores "
                              ++ splitGadgetName a
                              ++ ".gizmo (full merge-gizmo inverse; use-gizmo "
                              ++ host
                              ++ ")"
                        )
                        folds
                 )
              ++ (if null moves
                    then []
                    else
                      [ "  partial merge-gadget moves restore consumer gizmos only; to reassemble a"
                          ++ " dissolved source gizmo, detach each moved gadget then merge-gadget"
                          ++ " them back into a recreated source authority."
                      ]
                        ++ map
                          ( \a ->
                              let source = case splitProvenance a of
                                    Just (MovedFromGizmo s) -> s
                                    _ -> "?"
                               in "    detach "
                                    ++ splitGadgetName a
                                    ++ "  -> "
                                    ++ splitGadgetName a
                                    ++ ".gizmo (from "
                                    ++ source
                                    ++ ".gizmo)"
                          )
                          moves
                 )
              ++ [""]

isFoldProvenance :: Maybe MergeProvenance -> Bool
isFoldProvenance (Just (FoldedFromGizmo _)) = True
isFoldProvenance _ = False

isMoveProvenance :: Maybe MergeProvenance -> Bool
isMoveProvenance (Just (MovedFromGizmo _)) = True
isMoveProvenance _ = False

localAuthorityGadgetNames :: FilePath -> IO [String]
localAuthorityGadgetNames auth = do
  text <- RW.readFileStrict auth
  case Parser.parseGizmoText auth text of
    Left _ -> pure []
    Right g -> pure (map unGadgetName (M.keys (gizmoGadgets g)))

-- Partition an authority's lines into those declaring/using a gadget (as consumer)
-- and the rest.
partitionGadgetLines :: String -> [String] -> ([String], [String])
partitionGadgetLines gadget = foldr classify ([], [])
  where
    classify raw (mine, rest)
      | belongsToGadget gadget raw = (raw : mine, rest)
      | otherwise = (mine, raw : rest)

isSplitFromComment :: String -> Bool
isSplitFromComment raw =
  let trimmed = dropWhile (== ' ') raw
   in take 13 trimmed == "# split from "

isMergedFromComment :: String -> Bool
isMergedFromComment raw =
  let trimmed = dropWhile (== ' ') raw
   in take 14 trimmed == "# merged from "

isProvenanceComment :: String -> Bool
isProvenanceComment raw =
  let trimmed = dropWhile (== ' ') raw
   in isSplitFromComment raw
        || isMergedFromComment raw
        || take 15 trimmed == "# merged gadget "
        || take 11 trimmed == "# division: "

belongsToGadget :: String -> String -> Bool
belongsToGadget gadget raw = case words (takeWhile (/= '#') raw) of
  ("gadget" : g : _) -> g == gadget
  ("expose-lib" : g : _) -> g == gadget
  ("expose-bin" : g : _) -> g == gadget
  ("junction" : c : _) -> c == gadget
  _ -> gadgetMarker
  where
    trimmed = dropWhile (== ' ') raw
    hasPrefix p s = take (length p) s == p
    gadgetMarker =
      hasPrefix ("# merged from " ++ gadget ++ ".gizmo") trimmed
        || hasPrefix ("# merged gadget " ++ gadget ++ " ") trimmed
        || hasPrefix ("# division: op=merge-gizmo source=" ++ gadget ++ ".gizmo") trimmed
        || ( "# division: op=merge-gadget source=" `isPrefixOf` trimmed
               && ("gadget=" ++ gadget) `isInfixOf` trimmed
           )

-- Qualify a junction's provider with the source gizmo name (self -> machine:self)
-- so it resolves across the new gizmo boundary. Non-junction lines pass through.
qualifyProviderLine :: String -> String -> String
qualifyProviderLine gizmoName raw = case words raw of
  ("junction" : consumer : provider : rest) ->
    unwords ("junction" : consumer : qualify provider : rest)
  _ -> raw
  where
    qualify p = if ':' `elem` p then p else gizmoName ++ ":" ++ p

splitImportLinesFor :: [String] -> [String] -> [String]
splitImportLinesFor gadgetLines sourceLines =
  filter requiredImport sourceLines
  where
    aliases = nub (mapMaybe qualifiedProviderAlias (junctionProviders gadgetLines))
    requiredImport raw =
      case words (takeWhile (/= '#') raw) of
        ("use-gizmo" : alias : _) -> alias `elem` aliases
        _ -> False

qualifiedProviderAlias :: String -> Maybe String
qualifiedProviderAlias provider =
  case break (== ':') provider of
    (alias, ':' : _) -> Just alias
    _ -> Nothing

-- Move one gadget from a source gizmo into a target gizmo. Merge is only allowed
-- between junctioned gizmos (an existing use-gizmo link); otherwise essential
-- libraries or binaries would be lost. Junctions are requalified for the target:
-- providers reached via an import of the target collapse to intra-target
-- (machine:self -> self); providers that stay in the source must already be
-- reachable from the target via use-gizmo. The gadget's lines leave the source
-- authority; its cabal/buttons/onepush regenerate.
