{-|
Module: Elliot.Versioning.Manifest

Purpose:
	Read and write the per-gizmo version manifest.

	A gizmo, a gadget and a package can each carry a version. Cabal already
	versions packages, so their versions are read from the package rather than
	restated here; gizmo and gadget versions have no home in any existing
	descriptor, and inventing fields in .wire or .gadgets would mean changing
	schemas owned by wires and gizmos-and-gadgets. The manifest keeps the whole
	record in one file per gizmo instead, which is also what makes it
	straightforward for robocop to absorb later.

	The format is line-based to match the other descriptors in this codebase.
	A record line names the level, the object, its version and the content
	fingerprint that version was cut from. Indented note lines belong to the
	record above them, and a record may carry no notes at all -- an
	uncommented version must never be a blocker.
-}
module Elliot.Versioning.Manifest where

import Data.List
import qualified ReadWriteAndType as RW
data VersionLevel
  = GizmoLevel
  | GadgetLevel
  | PackageLevel
  deriving (Eq, Show)

data VersionRecord = VersionRecord
  { recordLevel :: VersionLevel,
    recordName :: String,
    recordVersion :: Integer,
    recordFingerprint :: String,
    recordNotes :: [String]
  }
  deriving (Eq, Show)

manifestHeader :: String
manifestHeader = "version-manifest 1"

levelName :: VersionLevel -> String
levelName GizmoLevel = "gizmo"
levelName GadgetLevel = "gadget"
levelName PackageLevel = "package"

levelFromName :: String -> Maybe VersionLevel
levelFromName "gizmo" = Just GizmoLevel
levelFromName "gadget" = Just GadgetLevel
levelFromName "package" = Just PackageLevel
levelFromName _ = Nothing

-- | Render a manifest. Records keep the order they are given so a diff of two
-- manifests stays readable.
renderManifest :: [VersionRecord] -> String
renderManifest records =
  unlines (manifestHeader : concatMap renderRecord records)

renderRecord :: VersionRecord -> [String]
renderRecord record =
  ( unwords
      [ levelName (recordLevel record),
        recordName record,
        show (recordVersion record),
        fingerprintOrDash (recordFingerprint record)
      ]
  )
    : map ("  note " ++) (recordNotes record)

fingerprintOrDash :: String -> String
fingerprintOrDash "" = "-"
fingerprintOrDash value = value

-- | Parse a manifest, ignoring blank lines, comments and the header.
parseManifest :: String -> [VersionRecord]
parseManifest text =
  collect (filter meaningful (lines text)) []
  where
    meaningful row =
      let trimmed = RW.trimBlock row
       in not (null trimmed)
            && not ("#" `isPrefixOf` trimmed)
            && trimmed /= manifestHeader
    collect [] acc = reverse acc
    collect (row : rest) acc =
      case parseRecordLine row of
        Nothing -> collect rest acc
        Just record ->
          let (noteRows, remaining) = span isNoteLine rest
              notes = map noteText noteRows
           in collect remaining (record {recordNotes = notes} : acc)

isNoteLine :: String -> Bool
isNoteLine row = "note " `isPrefixOf` RW.trimLine row

noteText :: String -> String
noteText row = RW.trimBlock (drop 5 (RW.trimLine row))

parseRecordLine :: String -> Maybe VersionRecord
parseRecordLine row =
  case words (RW.trimBlock row) of
    (level : name : version : rest) ->
      case (levelFromName level, readVersion version) of
        (Just parsedLevel, Just parsedVersion) ->
          Just
            VersionRecord
              { recordLevel = parsedLevel,
                recordName = name,
                recordVersion = parsedVersion,
                recordFingerprint = case rest of
                  (value : _) -> if value == "-" then "" else value
                  [] -> "",
                recordNotes = []
              }
        _ -> Nothing
    _ -> Nothing

readVersion :: String -> Maybe Integer
readVersion value =
  case reads value of
    [(parsed, "")] -> Just parsed
    _ -> Nothing

lookupRecord :: VersionLevel -> String -> [VersionRecord] -> Maybe VersionRecord
lookupRecord level name =
  find (\record -> recordLevel record == level && recordName record == name)

-- | Replace a record in place, or append it when the object is new.
upsertRecord :: VersionRecord -> [VersionRecord] -> [VersionRecord]
upsertRecord record records =
  case break matches records of
    (before, _ : after) -> before ++ record : after
    (before, []) -> before ++ [record]
  where
    matches existing =
      recordLevel existing == recordLevel record
        && recordName existing == recordName record
