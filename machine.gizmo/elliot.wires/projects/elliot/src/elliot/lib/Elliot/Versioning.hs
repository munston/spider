{-|
Module: Elliot.Versioning

Purpose:
	Versioning and publication across a gizmos collection.

	A collection holds separate .gizmo folders, so versions are deliberately not
	uniform across it: each gizmo, each gadget and each package carries its own.
	"publish" descends, recomputes content fingerprints, and bumps only what
	actually deviates from the last published state. Anything unchanged keeps its
	version.

	A bump asks for a note. Notes are supplied as a flat JSON object keyed by
	target, and a target may be given an empty note or omitted entirely -- an
	uncommented version is always allowed, because requiring prose must never
	stop a publication.

	This lives in elliot only until robocop exists to absorb it, so it avoids
	touching wires or gizmos-and-gadgets schemas.
-}
module Elliot.Versioning where

import Control.Monad
import Data.List
import Elliot.Versioning.Manifest
import Elliot.Versioning.Snapshot
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.Version as Version

data Target = Target
  { targetKey :: String,
    targetLevel :: VersionLevel,
    targetName :: String,
    targetRoot :: FilePath,
    targetManifest :: FilePath
  }
  deriving (Eq, Show)

-- | Every versionable object in a collection: each gizmo, each of its gadgets,
-- and each package inside those gadgets.
collectionTargets :: FilePath -> IO [Target]
collectionTargets collectionRoot = do
  entries <- sort <$> listDirectory collectionRoot
  fmap concat (mapM gizmoTargets [collectionRoot </> e | e <- entries, ".gizmo" `isSuffixOf` e])

gizmoTargets :: FilePath -> IO [Target]
gizmoTargets gizmoRootPath = do
  isDir <- doesDirectoryExist gizmoRootPath
  if not isDir
    then pure []
    else do
      let name = dropExtension (takeFileName gizmoRootPath)
          manifest = gizmoRootPath </> name ++ ".versions"
          authority = gizmoRootPath </> name ++ ".gadgets"
      hasAuthority <- doesFileExist authority
      if not hasAuthority
        then pure []
        else do
          authorityText <- RW.readFileStrict authority
          let gizmo = Target name GizmoLevel name gizmoRootPath manifest
          gadgets <- mapM (gadgetTarget gizmoRootPath manifest name) (gadgetEntries authorityText)
          packages <- fmap concat (mapM (packageTargets manifest name) gadgets)
          pure (gizmo : gadgets ++ packages)

-- | Gadget name and root directory, taken from "gadget <name> root=<dir>".
gadgetEntries :: String -> [(String, FilePath)]
gadgetEntries authorityText =
  [ (name, root)
  | row <- lines authorityText,
    ("gadget" : name : rest) <- [words (RW.trimBlock row)],
    Just root <- [findRootField rest]
  ]

findRootField :: [String] -> Maybe FilePath
findRootField fields =
  case [drop 5 field | field <- fields, "root=" `isPrefixOf` field] of
    (value : _) -> Just value
    [] -> Nothing

gadgetTarget :: FilePath -> FilePath -> String -> (String, FilePath) -> IO Target
gadgetTarget gizmoRootPath manifest gizmoName (name, root) =
  pure (Target (gizmoName ++ ":" ++ name) GadgetLevel name (gizmoRootPath </> root) manifest)

-- | Packages inside a gadget.
--
-- A package is a directory holding a .cabal file, found by descending through
-- the projects folder. Descent matters: some gadgets keep packages directly
-- under projects, others nest them a level or two deeper, and treating an
-- intermediate container as a package would version something that has no
-- identity of its own.
packageTargets :: FilePath -> String -> Target -> IO [Target]
packageTargets manifest _gizmoName gadget = do
  let projects = targetRoot gadget </> "projects"
  roots <- packageRootsUnder projects
  pure
    [ Target (targetKey gadget ++ ":" ++ takeFileName root) PackageLevel (takeFileName root) root manifest
    | root <- roots
    ]

packageRootsUnder :: FilePath -> IO [FilePath]
packageRootsUnder root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure []
    else do
      entries <- sort <$> listDirectory root
      here <- pure (any ((== ".cabal") . takeExtension) entries)
      if here
        then pure [root]
        else
          fmap concat $
            forM entries $ \entry ->
              if ignoredSnapshotEntry entry
                then pure []
                else do
                  let child = root </> entry
                  isDir <- doesDirectoryExist child
                  if isDir then packageRootsUnder child else pure []

data Deviation = Deviation
  { deviationTarget :: Target,
    deviationOldVersion :: Maybe Integer,
    deviationNewVersion :: Integer,
    deviationFingerprint :: String
  }

-- | Which targets have deviated from their published fingerprint.
--
-- A target with no record yet starts at version 1. A target whose fingerprint
-- still matches is left entirely alone.
planPublication :: FilePath -> IO [Deviation]
planPublication collectionRoot = do
  targets <- collectionTargets collectionRoot
  fmap concat (mapM deviationFor targets)

deviationFor :: Target -> IO [Deviation]
deviationFor target = do
  current <- snapshotFingerprint (targetRoot target)
  records <- readManifest (targetManifest target)
  case lookupRecord (targetLevel target) (targetName target) records of
    Nothing -> pure [Deviation target Nothing 1 current]
    Just record
      | recordFingerprint record == current -> pure []
      | otherwise ->
          pure [Deviation target (Just (recordVersion record)) (recordVersion record + 1) current]

readManifest :: FilePath -> IO [VersionRecord]
readManifest path = do
  exists <- doesFileExist path
  if not exists then pure [] else parseManifest <$> RW.readFileStrict path

-- | Record a publication in the collection's version config.
--
-- The manifests and this config answer different questions and are kept
-- separate on purpose. A manifest holds a fingerprint ledger saying which
-- targets changed; the config holds the released version each target reached,
-- which is the number a user is ever shown. Writing both here is what stops
-- the user-facing number from being restated by hand somewhere and drifting,
-- which is exactly how the connector came to report three different versions.
recordPublishedVersions :: FilePath -> [Deviation] -> IO [String]
recordPublishedVersions root deviations =
  forM deviations $ \deviation -> do
    let name = targetKey (deviationTarget deviation)
    released <- Version.bumpVersionIn (Version.versionConfigPath root) name
    pure ("version " ++ name ++ ": " ++ Version.renderVersion released)

-- | Apply a publication, writing each affected manifest once.
applyPublication :: [Deviation] -> [(String, String)] -> IO [String]
applyPublication deviations notes = do
  let manifests = nub (map (targetManifest . deviationTarget) deviations)
  forM manifests $ \manifest -> do
    existing <- readManifest manifest
    let mine = [d | d <- deviations, targetManifest (deviationTarget d) == manifest]
        updated = foldl (applyDeviation notes) existing mine
    RW.writeFileTextAs manifest (renderManifest updated)
    pure (manifest ++ ": " ++ show (length mine) ++ " record(s) updated")

applyDeviation :: [(String, String)] -> [VersionRecord] -> Deviation -> [VersionRecord]
applyDeviation notes records deviation =
  upsertRecord record records
  where
    target = deviationTarget deviation
    note = lookup (targetKey target) notes
    record =
      VersionRecord
        { recordLevel = targetLevel target,
          recordName = targetName target,
          recordVersion = deviationNewVersion deviation,
          recordFingerprint = deviationFingerprint deviation,
          recordNotes = [n | Just n <- [note], not (null (RW.trimBlock n))]
        }
