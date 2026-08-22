-- | The minimal frontend over the lifecycle operations Elliot exposes.
--
-- Micron is the binary the Windows connector ships. Nothing in this collection
-- that is vended as a program is unavailable as a library, so micron links the
-- toolset instead of shelling out to it: shipping calls 'Elliot.Ship.ship',
-- landing and crashing call operations-hs directly, and the safety stamp calls
-- wires directly. There is no gizmo-runtime process, no elliot.exe and no
-- elliot.config in any of it.
--
-- Linking makes the implementation self-contained. It does not make the
-- collection optional: ship, land and crash all operate *on* a tree, so one
-- still has to be named. See 'resolveCollection' for how it is chosen and, more
-- importantly, for where it is refused.
--
-- What makes this minimal is the refusal rather than the plumbing. Elliot
-- carries a large surface of structural, forks and cognition operations that a
-- connector has no business offering, so only the four lifecycle commands are
-- reachable and anything else is answered with usage. Widening this list is a
-- deliberate act, not something that happens by Elliot growing a command.
module LlambdaMicron where

import Control.Monad
import Data.List
import qualified Elliot.Ship as Ship
import qualified GizmoRuntime
import qualified LlambdaMicron.Cog as Cog
import qualified OperationsHost
import System.Directory
import System.Environment
import System.FilePath
import qualified Wires

data VerifiedRoute = VerifiedRoute
  { routeOption :: String,
    routeArgs :: [String],
    routePrecog :: String
  }
  deriving (Eq, Show)

data RouteOptout = RouteOptout
  { routeOptoutOption :: String,
    routeOptoutReason :: String
  }
  deriving (Eq, Show)

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute {routeOption = "cog-micron-command-surface", routeArgs = [], routePrecog = "\\s -> s == \"cog-micron-command-surface: ok\""},
    VerifiedRoute {routeOption = "cog-micron-collection-layouts", routeArgs = [], routePrecog = "\\s -> s == \"cog-micron-collection-layouts: ok\""},
    VerifiedRoute {routeOption = "cog-micron-build-classification", routeArgs = [], routePrecog = "\\s -> s == \"cog-micron-build-classification: ok\""},
    VerifiedRoute {routeOption = "cog-micron-build-dispatch", routeArgs = [], routePrecog = "\\s -> s == \"cog-micron-build-dispatch: ok\""},
    VerifiedRoute {routeOption = "cog-micron-gearbox", routeArgs = [], routePrecog = "\\s -> \"cog-micron-gearbox: ok\" `isInfixOf` s && \"gear-count: 7\" `isInfixOf` s && \"coherence: 0\" `isInfixOf` s && \"mock-detected: ok\" `isInfixOf` s && \"MICRON-TARGETED-BUILD\" `isInfixOf` s"}
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  [ RouteOptout {routeOptoutOption = "ship", routeOptoutReason = "stages and archives a real collection"},
    RouteOptout {routeOptoutOption = "land", routeOptoutReason = "mutates the governed origin and live tree"},
    RouteOptout {routeOptoutOption = "crash", routeOptoutReason = "mutates a governed lane and live tree"},
    RouteOptout {routeOptoutOption = "receive", routeOptoutReason = "applies and submits through the named lane's governed scratchpad"},
    RouteOptout {routeOptoutOption = "safety-advance", routeOptoutReason = "records the live collection safety stamp"}
  ]

-- | The whole of micron's surface.
-- LLAMBDA-DESIGN:MICRON-COMMAND-SURFACE
micronCommands :: [String]
micronCommands = ["ship", "land", "crash", "receive", "safety-advance"]

collectionRootFlag :: String
collectionRootFlag = "--collection-root"

-- | Entry point named by go-is.
go :: String -> [String] -> IO String
go option args =
  case option of
    "cog-micron-command-surface" -> pure (Cog.cogCommandSurface micronCommands)
    "cog-micron-collection-layouts" -> Cog.cogCollectionLayouts resolveCollection
    "cog-micron-build-classification" -> pure (Cog.cogBuildClassification targetedBuildSuccess buildUnavailable)
    "cog-micron-build-dispatch" -> Cog.cogBuildDispatch runTargetedBuild
    "cog-micron-gearbox" -> Cog.cogGearbox
    _ -> run (option : args)

run :: [String] -> IO String
run argv =
  let (chosen, args) = takeCollectionRoot argv
   in dispatch chosen args

dispatch :: Maybe FilePath -> [String] -> IO String
dispatch _ [] = pure usage
dispatch _ ("--list" : _) = pure (show micronCommands)
dispatch _ ("--help" : _) = pure usage
dispatch chosen ("ship" : args) = do
  -- LLAMBDA-DESIGN:MICRON-INPROCESS-LIFECYCLE
  root <- resolveCollection chosen
  Ship.ship [] root (listToMaybe args)
dispatch chosen ("land" : gizmo : gadget : agent : patch : rest) =
  landing OperationsHost.gadgetLand chosen gizmo gadget agent patch rest
dispatch chosen ("crash" : gizmo : gadget : agent : patch : rest) =
  landing OperationsHost.gadgetCrash chosen gizmo gadget agent patch rest
dispatch chosen ("receive" : gizmo : gadget : agent : patch : rest) =
  receiveLanding chosen gizmo gadget agent patch rest
dispatch _ ("land" : _) = pure (landUsage "land")
dispatch _ ("crash" : _) = pure (landUsage "crash")
dispatch _ ("receive" : _) = pure (landUsage "receive")
dispatch chosen ("safety-advance" : _) = do
  root <- resolveCollection chosen
  Wires.go "--codebase-safety-advance" [root]
dispatch _ (command : _) = pure (unknown command)

-- | Receive through the conventional persistent scratchpad route.
--
-- Whether another lane happens to be active is not a permission boundary. A
-- downloaded patch is always opened or applied in the named lane's clean
-- scratchpad, then submitted through renewal, amalgamation and promotion.
receiveLanding :: Maybe FilePath -> String -> String -> String -> FilePath -> [String] -> IO String
receiveLanding chosen gizmo gadget agent patch rest = do
  root <- resolveCollection chosen
  absolutePatch <- makeAbsolute patch
  -- Crash rather than the amalgamating landing.
  --
  -- An online submission is one agent's patch against one lane, and with a
  -- single implementing agent there is no second history to interleave. The
  -- amalgamating path ran the whole multi-lane protocol regardless -- a
  -- scratchpad, a replay snapshot, an epoch, a stacking pass and a promotion
  -- worktree -- to reach the commit the lane already held. Crash lands the
  -- patch, compiles the packages it touches, and fast-forwards main.
  --
  -- It refuses rather than forces if main moved underneath, which is the point
  -- at which a second contributing agent exists and amalgamation is the right
  -- call. That is now an explicit operation instead of the default toll.
  OperationsHost.gadgetCrash root gizmo gadget agent absolutePatch (OperationsHost.landProfile rest)
  -- gadgetCrash has already compiled every touched package before committing and
  -- promoting. A second gadget-onepush here can fail for reasons unrelated to
  -- the verified patch and falsely turn a successful landing into a failure.
  pure "landed and built\n"

-- | Pull @--collection-root PATH@ out of the argument list.
--
-- This is a command line option and nothing else. It is never read from a patch,
-- an envelope or any other downloaded content: a patch that could name the tree
-- it lands into would choose its own target, which is the whole point of having
-- the connector resolve the root from its allowlist before micron is invoked.
takeCollectionRoot :: [String] -> (Maybe FilePath, [String])
takeCollectionRoot [] = (Nothing, [])
takeCollectionRoot (flag : value : rest)
  | flag == collectionRootFlag = (Just value, snd (takeCollectionRoot rest))
takeCollectionRoot (arg : rest) =
  let (found, kept) = takeCollectionRoot rest
   in (found, arg : kept)

-- | The collection to operate on.
--
-- Given @--collection-root@ the named tree is used, which is how the connector
-- hands over a root it has already resolved from its allowlist. Without the
-- flag, Micron walks upward from its executable to the nearest @.gizmos@
-- ancestor. That covers both the source-tree installation and the minimal
-- @<collection>/bin/llambda-micron.exe@ layout.
--
-- A collection is either source-bearing, with @machine.gizmo@, or explicitly
-- Micron-only, with @bin/llambda-micron.exe@. The suffix and one of those two
-- layouts are both required, so an arbitrary directory is never accepted.
-- LLAMBDA-DESIGN:MICRON-TRUSTED-COLLECTION
resolveCollection :: Maybe FilePath -> IO FilePath
resolveCollection chosen = do
  candidate <- case chosen of
    Just path -> canonicalizePath path
    Nothing -> do
      self <- getExecutablePath
      start <- canonicalizePath (takeDirectory self)
      found <- findCollectionAncestor start
      maybe (fail (noCollection chosen start)) pure found
  valid <- isGizmosCollection candidate
  unless valid (fail (noCollection chosen candidate))
  pure candidate

findCollectionAncestor :: FilePath -> IO (Maybe FilePath)
findCollectionAncestor candidate = do
  valid <- isGizmosCollection candidate
  if valid
    then pure (Just candidate)
    else do
      let parent = takeDirectory candidate
      if parent == candidate
        then pure Nothing
        else findCollectionAncestor parent

isGizmosCollection :: FilePath -> IO Bool
isGizmosCollection candidate = do
  let base = takeFileName (dropTrailingPathSeparator candidate)
  machine <- doesDirectoryExist (candidate </> "machine.gizmo")
  micron <- doesFileExist (candidate </> "bin" </> "llambda-micron.exe")
  pure (".gizmos" `isSuffixOf` base && (machine || micron))

noCollection :: Maybe FilePath -> FilePath -> String
noCollection chosen candidate =
  case chosen of
    Just _ -> "llambda-micron: not a gizmos collection: " ++ candidate
    Nothing ->
      "llambda-micron: no gizmos collection at or above "
        ++ candidate
        ++ "\n  name a trusted collection with "
        ++ collectionRootFlag
        ++ " <path>"

-- | Land or crash a patch, whichever composite was handed in.
--
-- The patch is made absolute before the call because both operations spend
-- their middle stages inside a dedicated clone, where a path relative to the
-- caller's directory would no longer name the same file.
landing ::
  (FilePath -> String -> String -> String -> FilePath -> String -> IO ()) ->
  Maybe FilePath -> String -> String -> String -> FilePath -> [String] -> IO String
landing operation chosen gizmo gadget agent patch rest = do
  root <- resolveCollection chosen
  absolutePatch <- makeAbsolute patch
  operation root gizmo gadget agent absolutePatch (profileOf rest)
  buildLanded root gizmo gadget

-- | Build the gadget a patch just landed into, and report what the compiler said.
--
-- Landing on its own only moves code: it clones, merges, lands, promotes and
-- copies the gizmo over the live tree, and never invokes a compiler. A patch
-- that does not compile therefore landed "successfully" and nothing said
-- otherwise, which is useless to an agent waiting to hear whether its change
-- worked.
--
-- The build runs through the gizmo-runtime library rather than a spawned
-- executable, so it works wherever micron works. Its output carries the build
-- pretifier's tagged lines, and the connector reads the diagnostics straight out
-- of them, which is why this is returned rather than discarded.
buildLanded :: FilePath -> String -> String -> IO String
buildLanded root gizmo gadget = do
  let authority = root </> (gizmo ++ ".gizmo") </> (gizmo ++ ".gadgets")
  present <- doesFileExist authority
  if not present
    then pure (buildUnavailable authority)
    else runTargetedBuild (GizmoRuntime.dispatch ["gadget-onepush", authority, gadget, "--install-only"])

-- | Attach the success marker only after the build action has returned.
--
-- A thrown compiler failure bypasses this function's formatter, so failure text
-- can never be decorated with the marker the connector treats as build_ok.
-- LLAMBDA-DESIGN:MICRON-TARGETED-BUILD
runTargetedBuild :: IO String -> IO String
runTargetedBuild action = targetedBuildSuccess <$> action

targetedBuildSuccess :: String -> String
targetedBuildSuccess report = report ++ "\nlanded and built\n"

buildUnavailable :: FilePath -> String
buildUnavailable authority = "landed; no authority to build at " ++ authority ++ "\n"

profileOf :: [String] -> String
profileOf ("--profile" : value : _) = value
profileOf (_ : more) = profileOf more
profileOf [] = "quick"

listToMaybe :: [a] -> Maybe a
listToMaybe [] = Nothing
listToMaybe (x : _) = Just x

unknown :: String -> String
unknown command =
  "llambda-micron: not a micron command: " ++ command ++ "\n\n" ++ usage

landUsage :: String -> String
landUsage command =
  "usage: llambda-micron " ++ command ++ " <gizmo> <gadget> <agent> <patch.json> [--profile p]\n"

usage :: String
usage =
  unlines
    [ "llambda-micron -- minimal frontend for the Elliot lifecycle operations",
      "",
      "  ship [outdir]          stage, clean and archive the collection as source only",
      "  land <gizmo> <gadget> <agent> <patch.json> [--profile p]   governed landing",
      "  crash <gizmo> <gadget> <agent> <patch.json> [--profile p]  land onto one lane only",
      "  receive <gizmo> <gadget> <agent> <patch.json> [--profile p] submit through a clean scratchpad",
      "  safety-advance         record the .hs fingerprint stamp",
      "",
      "  --collection-root P    operate on the collection at P, rather than the one",
      "                         micron is installed into. The connector passes a root",
      "                         it resolved from its allowlist; a patch never names one.",
      "  --list                 the commands micron exposes",
      "",
      "Elliot's remaining commands are deliberately not reachable from here."
    ]
