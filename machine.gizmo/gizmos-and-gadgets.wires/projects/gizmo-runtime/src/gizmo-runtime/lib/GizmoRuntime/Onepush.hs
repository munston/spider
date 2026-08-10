module GizmoRuntime.Onepush where

import Data.Char
import Data.List
import Data.Maybe
import GizmoRuntime.Model
import System.Directory
import System.Exit
import System.FilePath
import System.Info
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
-- A gadget's onepush is a built-in operation derived from the gadget's identity
-- as a .wires root, not an exposed program borrowed across a junction. It lives
-- at the gadget root as onepush.bat / onepush.cmd / onepush.sh. This module only
-- resolves and reports that gadget-local script; it never runs anything and never
-- consults ambient PATH or another gadget's bin surface.

data OnepushCandidate = OnepushCandidate
  { candidateScript :: FilePath,
    candidatePath :: FilePath,
    candidatePresent :: Bool
  }
  deriving (Eq, Show)

data OnepushLocation = OnepushLocation
  { onepushGadget :: GadgetName,
    onepushGadgetRoot :: FilePath,
    onepushCandidates :: [OnepushCandidate],
    onepushResolved :: Maybe FilePath
  }
  deriving (Eq, Show)

-- The gadget endpoints the gate may target. These are built-in operations of any
-- .wires gadget, addressable the same way: a script at the gadget root. The gate
-- targets only this known set, never an arbitrary script.
gadgetEndpoints :: [String]
gadgetEndpoints = ["onepush", "installer", "uninstaller"]

-- Candidate script names for an endpoint in host-preferred order. The resolved
-- script is the first that exists, so a gadget shipping both .bat and .sh resolves
-- to the host-native variant.
endpointCandidateNames :: String -> [FilePath]
endpointCandidateNames base
  | isWindowsHost = [base ++ ".bat", base ++ ".cmd", base ++ ".sh"]
  | otherwise = [base ++ ".sh", base ++ ".bat", base ++ ".cmd"]

onepushCandidateNames :: [FilePath]
onepushCandidateNames = endpointCandidateNames "onepush"

isWindowsHost :: Bool
isWindowsHost = os == "mingw32"

-- A gadget view for a bare .wires target that has not been promoted into a gizmo.
-- There is no .gadgets authority here: the onepush is addressable purely from the
-- folder's .wires identity. The logical name is the folder name with .wires
-- stripped, mirroring how an authority file would name the gadget (self.wires ->
-- self). The cabal field is filled for shape only; onepush location ignores it.
gadgetFromWiresRoot :: FilePath -> Gadget
gadgetFromWiresRoot path =
  Gadget
    { gadgetName = GadgetName (wiresTargetName root),
      gadgetRoot = root,
      gadgetCabalProject = normalise (root </> "cabal.project"),
      gadgetExposedPackages = [],
      gadgetExposedBins = []
    }
  where
    root = normalise path

wiresTargetName :: FilePath -> String
wiresTargetName root =
  let base = takeFileName (dropTrailingPathSeparator root)
   in if ".wires" `isSuffixOf` base
        then take (length base - length ".wires") base
        else base

-- Resolve a gadget's own endpoint script. Fails only when the gadget root is not
-- a .wires gadget, because addressability is the property being proved here; the
-- absence of a script on disk is reported as data, not an error.
locateEndpoint :: String -> Gadget -> IO (Either String OnepushLocation)
locateEndpoint base gadget
  | not (isGadgetRoot root) =
      pure (Left ("gadget root is not a .wires gadget: " ++ root))
  | otherwise = do
      candidates <- mapM (probe root) (endpointCandidateNames base)
      let resolved = candidatePath <$> listToMaybe (filter candidatePresent candidates)
      pure $
        Right
          OnepushLocation
            { onepushGadget = gadgetName gadget,
              onepushGadgetRoot = root,
              onepushCandidates = candidates,
              onepushResolved = resolved
            }
  where
    root = gadgetRoot gadget
    probe r name = do
      let p = normalise (r </> name)
      present <- doesFileExist p
      pure (OnepushCandidate name p present)

locateOnepush :: Gadget -> IO (Either String OnepushLocation)
locateOnepush = locateEndpoint "onepush"

renderOnepushLocation :: OnepushLocation -> String
renderOnepushLocation loc =
  unlines $
    [ "gadget: " ++ unGadgetName (onepushGadget loc),
      "gadget-root: " ++ onepushGadgetRoot loc,
      "is-wires-gadget: yes",
      "onepush-candidates:"
    ]
      ++ map renderCandidate (onepushCandidates loc)
      ++ ["resolved-onepush: " ++ fromMaybe "<none>" (onepushResolved loc)]
  where
    renderCandidate c =
      "  - "
        ++ candidatePath c
        ++ " ["
        ++ (if candidatePresent c then "present" else "missing")
        ++ "]"

-- Run a gadget endpoint: set the working directory to the gadget root and call
-- the resolved script in place, forwarding args (e.g. --install-only). This is the
-- whole of the gate's endpoint role -- it does not route the gadget's individual
-- tools; the script is %~dp0-relative and drives its own bin from there.
runGadgetScript :: FilePath -> FilePath -> [String] -> IO ExitCode
runGadgetScript script workdir args = do
  -- Both paths must be absolute before the process starts. cwd is switched to
  -- the gadget root, so a script path that was resolved relative to the caller's
  -- directory stops resolving the moment the switch happens, and Windows reports
  -- only "The Cmd.system cannot find the path specified." That made every endpoint
  -- unreachable whenever the authority was passed as a relative path.
  absScript <- makeAbsolute script
  absWorkdir <- makeAbsolute workdir
  let spec = case map toLower (takeExtension absScript) of
        ".bat" -> Cmd.proc "cmd" (["/c", absScript] ++ args)
        ".cmd" -> Cmd.proc "cmd" (["/c", absScript] ++ args)
        ".sh" -> Cmd.proc "sh" (absScript : args)
        _ -> Cmd.proc absScript args
  (_, _, _, ph) <- Cmd.createProcess (Cmd.inDirectory absWorkdir spec)
  Cmd.waitForProcess ph
