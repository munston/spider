{-|
Module: Elliot.Bootstrap

Purpose:
	Reach a gadget's tools at either tier, and protect the bootstrap tier.

	Every gadget that ships executables keeps two copies of them. The top tier,
	<gadget>.wires/bin, is what everything normally runs. The bootstrap tier,
	<gadget>.wires/projects/bin, is the known-good copy that rebuilds the other
	one, and it is what makes a tool able to rebuild itself.

	That matters most when a diff modifies the very tool applying it. Refactoring
	elliot's own refactoring operations out into robocop is exactly that case:
	the top-tier elliot is mid-change, so the operation must run from the
	bootstrap tier, which is not being touched.

	Because the bootstrap tier is the fallback, routine installation must never
	write to it. Installing updates the top tier only. Refreshing the bootstrap
	tier is a separate, explicit act, and is guarded accordingly -- an install
	that silently replaced the fallback would leave nothing to fall back to.
-}
module Elliot.Bootstrap where

import Data.List
import System.Directory
import System.FilePath

data ToolTier
  = TopTier
  | BootstrapTier
  deriving (Eq, Show)

tierName :: ToolTier -> String
tierName TopTier = "top"
tierName BootstrapTier = "bootstrap"

-- | Pick the tier from a flag list, defaulting to top.
--
-- Top is the default everywhere, including when bootstrap tools are what is
-- being installed: the bootstrap tier is only ever written deliberately.
tierFromFlags :: [String] -> ToolTier
tierFromFlags flags
  | "--bootstrap" `elem` flags = BootstrapTier
  | otherwise = TopTier

-- | The bootstrap copy that corresponds to a resolved top-tier program.
--
-- A resolved program sits at <wiresRoot>/bin/<prog>, so the parent of its
-- directory is the wires root and the bootstrap copy hangs off projects/bin
-- there. Deriving it this way keeps the gate's junction-aware resolution: a
-- gadget's tools frequently live in another gadget entirely.
bootstrapCounterpart :: FilePath -> FilePath
bootstrapCounterpart resolvedTop =
  wiresRoot </> "projects" </> "bin" </> takeFileName resolvedTop
  where
    wiresRoot = takeDirectory (takeDirectory resolvedTop)

tierPath :: ToolTier -> FilePath -> FilePath
tierPath TopTier resolvedTop = resolvedTop
tierPath BootstrapTier resolvedTop = bootstrapCounterpart resolvedTop

-- | Report where a tool is, and whether that copy exists.
describeTool :: ToolTier -> String -> String -> FilePath -> IO String
describeTool tier gadget program resolvedTop = do
  let path = tierPath tier resolvedTop
  present <- doesFileExist path
  pure $
    unlines
      [ "tool: " ++ gadget ++ ":" ++ program,
        "  tier: " ++ tierName tier,
        "  path: " ++ path,
        "  present: " ++ (if present then "yes" else "no")
      ]

-- | Refuse to run a tool from a tier that has no copy.
--
-- Falling back to the other tier silently would defeat the point: a diff asking
-- for the bootstrap copy is asking precisely because the top copy is unsafe to
-- use right now.
requireTool :: ToolTier -> String -> String -> FilePath -> IO FilePath
requireTool tier gadget program resolvedTop = do
  let path = tierPath tier resolvedTop
  present <- doesFileExist path
  if present
    then pure path
    else
      fail
        ( tierName tier
            ++ " tool not present for "
            ++ gadget
            ++ ":"
            ++ program
            ++ ": "
            ++ path
            ++ bootstrapAdvice tier
        )

bootstrapAdvice :: ToolTier -> String
bootstrapAdvice BootstrapTier =
  "\n  the bootstrap tier is refreshed only by an explicit --rebuild-bootstrap-tools"
bootstrapAdvice TopTier = ""

-- | Whether a request to write the bootstrap tier was made explicitly.
--
-- Guarded rather than inferred. The bootstrap tier is a fallback, and a
-- fallback that any routine install can overwrite is not a fallback.
rebuildBootstrapRequested :: [String] -> Bool
rebuildBootstrapRequested flags = "--rebuild-bootstrap-tools" `elem` flags

-- | The deploy scripts a gadget uses to write each tier.
--
-- deploy-to-top writes the top tier, deploy-to-projects writes the bootstrap
-- tier. Each is driven by the other tier's tools, so neither can brick itself.
deployScriptFor :: ToolTier -> FilePath -> FilePath
deployScriptFor TopTier packageRoot = packageRoot </> "deploy-to-top.bat"
deployScriptFor BootstrapTier packageRoot = packageRoot </> "deploy-to-projects.bat"

-- | Which tiers an install should write, given its flags.
tiersToInstall :: [String] -> [ToolTier]
tiersToInstall flags
  | rebuildBootstrapRequested flags = [TopTier, BootstrapTier]
  | otherwise = [TopTier]

renderInstallPlan :: String -> [String] -> String
renderInstallPlan gadget flags =
  unlines
    ( ("install-tools: " ++ gadget)
        : [ "  tier: " ++ tierName tier | tier <- tiersToInstall flags
          ]
        ++ [ "  bootstrap tier left untouched (pass --rebuild-bootstrap-tools to refresh it)"
           | not (rebuildBootstrapRequested flags)
           ]
    )

-- | Split a command line into the tool's own flags and the arguments to pass on.
--
-- Everything after "--" belongs to the tool, so a tool flag can never be
-- mistaken for one of ours.
splitToolArgs :: [String] -> ([String], [String])
splitToolArgs argv =
  case break (== "--") argv of
    (before, _ : after) -> (before, after)
    (before, []) -> (before, [])
