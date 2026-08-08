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
import qualified Elliot.Ship as Ship
import qualified GizmoRuntime
import qualified OperationsHost
import System.Directory
import System.Environment
import System.FilePath
import qualified Wires

-- | The whole of micron's surface.
micronCommands :: [String]
micronCommands = ["ship", "land", "crash", "safety-advance"]

collectionRootFlag :: String
collectionRootFlag = "--collection-root"

-- | Entry point named by go-is.
go :: String -> [String] -> IO String
go option args = run (option : args)

run :: [String] -> IO String
run argv =
  let (chosen, args) = takeCollectionRoot argv
   in dispatch chosen args

dispatch :: Maybe FilePath -> [String] -> IO String
dispatch _ [] = pure usage
dispatch _ ("--list" : _) = pure (show micronCommands)
dispatch _ ("--help" : _) = pure usage
dispatch chosen ("ship" : args) = do
  root <- resolveCollection chosen
  Ship.ship [] root (listToMaybe args)
dispatch chosen ("land" : gizmo : gadget : agent : patch : rest) =
  landing OperationsHost.gadgetLand chosen gizmo gadget agent patch rest
dispatch chosen ("crash" : gizmo : gadget : agent : patch : rest) =
  landing OperationsHost.gadgetCrash chosen gizmo gadget agent patch rest
dispatch _ ("land" : _) = pure (landUsage "land")
dispatch _ ("crash" : _) = pure (landUsage "crash")
dispatch chosen ("safety-advance" : _) = do
  root <- resolveCollection chosen
  Wires.go "--codebase-safety-advance" [root]
dispatch _ (command : _) = pure (unknown command)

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
-- hands over a root it has already resolved from its allowlist, and how a
-- developer points micron at a tree other than the one it lives in. Otherwise
-- micron falls back to the collection it was installed into, four directories
-- above the executable, which is the convenient in-tree default.
--
-- Either way the tree must actually be a collection. A packaged micron on a
-- machine with no registered collection therefore says so plainly rather than
-- operating on whatever happens to be nearby.
resolveCollection :: Maybe FilePath -> IO FilePath
resolveCollection chosen = do
  candidate <- case chosen of
    Just path -> canonicalizePath path
    Nothing -> do
      self <- getExecutablePath
      canonicalizePath (takeDirectory self </> ".." </> ".." </> "..")
  present <- doesDirectoryExist (candidate </> "machine.gizmo")
  unless present (fail (noCollection chosen candidate))
  pure candidate

noCollection :: Maybe FilePath -> FilePath -> String
noCollection chosen candidate =
  case chosen of
    Just _ -> "llambda-micron: not a gizmos collection: " ++ candidate
    Nothing ->
      "llambda-micron: no gizmos collection at "
        ++ candidate
        ++ "\n  this build is installed without a source tree; name one with "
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
    then pure ("landed; no authority to build at " ++ authority ++ "\n")
    else do
      report <- GizmoRuntime.dispatch ["gadget-onepush", authority, gadget, "--install-only"]
      pure (report ++ "\nlanded and built\n")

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
      "  safety-advance         record the .hs fingerprint stamp",
      "",
      "  --collection-root P    operate on the collection at P, rather than the one",
      "                         micron is installed into. The connector passes a root",
      "                         it resolved from its allowlist; a patch never names one.",
      "  --list                 the commands micron exposes",
      "",
      "Elliot's remaining commands are deliberately not reachable from here."
    ]
