{-|
Module: Elliot.Cog.Tooling

Purpose:
	Cog routes over the tooling that carries changes, rather than over the
	changes themselves.

	The module transfer cogs check that elliot can move code correctly. These
	check the two contracts that decide whether such a move is safe to attempt
	at all: which copy of a tool a diff runs from, and what a published version
	is allowed to look like. Both were specified as rules before they were
	written, and a rule that is never executed is a comment, so each rule here
	appears as a case that fails loudly when the behaviour drifts away from it.

	Every check is pure. A cog route that needs a repository, a network or a
	build has to be skipped whenever those are absent, which makes it silent
	exactly when it would be most useful; these have no such excuse available.
-}
module Elliot.Cog.Tooling where

import Data.List
import Elliot.Bootstrap
import Elliot.Versioning.Manifest
import System.FilePath

-- | The bootstrap tier's protections.
--
-- The point of two tiers is that a diff modifying a tool can still run that
-- tool, so the properties worth pinning are the ones that keep the fallback
-- intact: top is what you get unless you ask otherwise, and the bootstrap copy
-- is written only when it is named explicitly. If installing ever starts
-- refreshing the bootstrap tier as a convenience, there is no longer anything
-- to fall back to, and the failure would only show up during a recovery.
cogBootstrapTiers :: IO String
cogBootstrapTiers = pure (report "cog-bootstrap-tiers" checks)
  where
    resolvedTop = "C:" </> "collection" </> "elliot.wires" </> "bin" </> "elliot.exe"
    expectedCounterpart =
      "C:" </> "collection" </> "elliot.wires" </> "projects" </> "bin" </> "elliot.exe"
    checks =
      [ ("default-tier-is-top", tierFromFlags [] == TopTier),
        ("bootstrap-tier-is-opt-in", tierFromFlags ["--bootstrap"] == BootstrapTier),
        ("install-writes-top-only", tiersToInstall [] == [TopTier]),
        ("ordinary-flags-spare-bootstrap", BootstrapTier `notElem` tiersToInstall ["--bootstrap"]),
        ("protected-call-writes-both", tiersToInstall ["--rebuild-bootstrap-tools"] == [TopTier, BootstrapTier]),
        ("rebuild-is-never-inferred", not (rebuildBootstrapRequested ["--bootstrap"])),
        ("rebuild-is-honoured-when-named", rebuildBootstrapRequested ["--rebuild-bootstrap-tools"]),
        ("plan-declares-bootstrap-spared", "left untouched" `isInfixOf` renderInstallPlan "elliot" []),
        ("plan-omits-that-claim-when-rebuilding", not ("left untouched" `isInfixOf` renderInstallPlan "elliot" ["--rebuild-bootstrap-tools"])),
        ("counterpart-hangs-off-projects-bin", bootstrapCounterpart resolvedTop == expectedCounterpart),
        ("counterpart-keeps-the-program-name", takeFileName (bootstrapCounterpart resolvedTop) == "elliot.exe"),
        ("top-tier-path-is-the-resolved-one", tierPath TopTier resolvedTop == resolvedTop),
        ("tiers-do-not-share-a-path", tierPath TopTier resolvedTop /= tierPath BootstrapTier resolvedTop),
        ("each-tier-has-its-own-deploy-script", deployScriptFor TopTier "pkg" /= deployScriptFor BootstrapTier "pkg"),
        ("tool-flags-stop-at-the-separator", splitToolArgs ["--bootstrap", "--", "--bootstrap"] == (["--bootstrap"], ["--bootstrap"])),
        ("absent-separator-passes-nothing-on", splitToolArgs ["--bootstrap"] == (["--bootstrap"], []))
      ]

-- | What a published version is allowed to look like.
--
-- The manifest is the only record that a version was ever cut, so it has to
-- survive a round trip exactly. The case that matters most is the one that
-- looks like an omission: a version carrying no note at all. Requiring a note
-- would make an unexplained bump impossible to record, and the bump would then
-- simply not be recorded, which is worse than recording it bare.
cogVersionManifest :: IO String
cogVersionManifest = pure (report "cog-version-manifest" checks)
  where
    noted = VersionRecord GizmoLevel "machine" 1 "1a2b3c" ["first governed milestone"]
    silent = VersionRecord GadgetLevel "elliot" 1 "" []
    package = VersionRecord PackageLevel "elliot" 2 "4d5e6f" ["carried the transfer tools", "and the tier split"]
    records = [noted, silent, package]
    rendered = renderManifest records
    parsed = parseManifest rendered
    checks =
      [ ("round-trip-is-exact", parsed == records),
        ("uncommented-version-survives", parseManifest (renderManifest [silent]) == [silent]),
        ("uncommented-version-is-not-dropped", length parsed == 3),
        ("notes-stay-with-their-own-record", map recordNotes parsed == [["first governed milestone"], [], ["carried the transfer tools", "and the tier split"]]),
        ("absent-fingerprint-renders-as-a-dash", "gadget elliot 1 -" `elem` map trimEnds (lines rendered)),
        ("dash-parses-back-to-absent", all (\r -> recordFingerprint r /= "-") parsed),
        ("header-is-emitted-once", length (filter (== manifestHeader) (map trimEnds (lines rendered))) == 1),
        ("levels-round-trip", map recordLevel parsed == [GizmoLevel, GadgetLevel, PackageLevel]),
        ("versions-round-trip", map recordVersion parsed == [1, 1, 2]),
        ("upsert-replaces-in-place", upsertRecord (silent {recordVersion = 7}) records == [noted, silent {recordVersion = 7}, package]),
        ("upsert-appends-an-unknown-object", length (upsertRecord (VersionRecord GadgetLevel "robocop" 1 "" []) records) == 4),
        ("lookup-finds-by-level-and-name", fmap recordVersion (lookupRecord PackageLevel "elliot" records) == Just 2),
        ("lookup-does-not-cross-levels", fmap recordVersion (lookupRecord GadgetLevel "elliot" records) == Just 1)
      ]

-- | Render a route result in the shape the cog harness checks.
--
-- Failures name themselves. A route that reported only pass or fail would send
-- the reader back to the source to work out which property broke, and the whole
-- value of running these is that they say what changed.
report :: String -> [(String, Bool)] -> String
report route checks =
  unlines
    ( (route ++ ": " ++ (if null failures then "ok" else "fail"))
        : ["  checks: " ++ show (length checks)]
        ++ ["  failed: " ++ name | name <- failures]
    )
  where
    failures = [name | (name, passed) <- checks, not passed]

trimEnds :: String -> String
trimEnds = dropWhile (`elem` " \t") . reverse . dropWhile (`elem` " \t\r") . reverse
