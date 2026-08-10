{-|
Module: Elliot.Versioning.Report

Purpose:
	Render publication plans and parse the notes that accompany a bump.

	A plan is emitted as JSON so it can be filled in and handed straight back as
	the notes input. Notes are a flat object keyed by target, and every key is
	optional: a target with no entry, or an empty one, publishes without a note.
	That is deliberate -- requiring prose must never block a publication.
-}
module Elliot.Versioning.Report where

import Data.List
import Elliot.Versioning
import Elliot.Versioning.Manifest
import qualified ReadWriteAndType as RW

-- | The plan doubles as a template for the notes file.
renderPlan :: [Deviation] -> String
renderPlan [] = "{\n  \"publish\": \"no deviation; nothing to bump\"\n}\n"
renderPlan deviations =
  unlines
    ( ["{"]
        ++ ["  \"notes\": {"]
        ++ intersperseCommas (map planEntry deviations)
        ++ ["  },"]
        ++ ["  \"plan\": ["]
        ++ intersperseCommas (map planSummary deviations)
        ++ ["  ]"]
        ++ ["}"]
    )

intersperseCommas :: [String] -> [String]
intersperseCommas [] = []
intersperseCommas [x] = [x]
intersperseCommas (x : xs) = (x ++ ",") : intersperseCommas xs

planEntry :: Deviation -> String
planEntry deviation =
  "    " ++ quoted (targetKey (deviationTarget deviation)) ++ ": \"\""

planSummary :: Deviation -> String
planSummary deviation =
  "    {"
    ++ "\"target\": "
    ++ quoted (targetKey (deviationTarget deviation))
    ++ ", \"level\": "
    ++ quoted (levelName (targetLevel (deviationTarget deviation)))
    ++ ", \"from\": "
    ++ maybe "null" show (deviationOldVersion deviation)
    ++ ", \"to\": "
    ++ show (deviationNewVersion deviation)
    ++ "}"

quoted :: String -> String
quoted value = "\"" ++ concatMap escape value ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c = [c]

-- | Pull "key": "value" pairs out of a flat notes object.
--
-- Deliberately tolerant: anything that is not a well formed pair is skipped
-- rather than rejected, so a hand written or partially filled notes file still
-- publishes what it can.
parseNotes :: String -> [(String, String)]
parseNotes text = go (dropWhile (/= '"') text)
  where
    go [] = []
    go rest =
      case readQuoted rest of
        Nothing -> []
        Just (key, afterKey) ->
          case dropWhile (/= '"') (dropWhile (/= ':') afterKey) of
            [] -> [(key, "")]
            valueStart ->
              case readQuoted valueStart of
                Nothing -> [(key, "")]
                Just (value, afterValue) ->
                  (key, RW.trimBlock value) : go (dropWhile (/= '"') afterValue)

readQuoted :: String -> Maybe (String, String)
readQuoted ('"' : rest) = collect rest ""
  where
    collect [] _ = Nothing
    collect ('\\' : c : cs) acc = collect cs (c : acc)
    collect ('"' : cs) acc = Just (reverse acc, cs)
    collect (c : cs) acc = collect cs (c : acc)
readQuoted _ = Nothing

-- | Human readable current state, for "elliot versions".
renderVersions :: [(Target, Maybe VersionRecord)] -> String
renderVersions rows =
  unlines ("versions:" : concatMap renderRow rows)
  where
    renderRow (target, record) =
      ( "  "
          ++ levelName (targetLevel target)
          ++ " "
          ++ targetKey target
          ++ " "
          ++ maybe "(unpublished)" (show . recordVersion) record
      )
        : map ("      note " ++) (maybe [] recordNotes record)
