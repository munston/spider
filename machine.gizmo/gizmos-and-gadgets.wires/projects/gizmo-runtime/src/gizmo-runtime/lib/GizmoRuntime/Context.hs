module GizmoRuntime.Context where

import GizmoRuntime.Model
import System.FilePath

data GadgetContext = GadgetContext
  { contextGizmoName :: GizmoName,
    contextGizmoRoot :: FilePath,
    contextGadgetName :: GadgetName,
    contextGadgetRoot :: FilePath,
    contextCabalProject :: FilePath,
    contextEffectiveCabalProject :: FilePath,
    contextOwnedRoots :: [FilePath],
    contextOwnBinPaths :: [FilePath],
    contextJunctionLibraryPaths :: [FilePath],
    contextJunctionBinSurface :: [FilePath]
  }
  deriving (Eq, Show)

buildGadgetContext :: Gizmo -> GadgetName -> Either String GadgetContext
buildGadgetContext g name = do
  gadget <- lookupGadget name g
  plan <- junctionPlanFor g name
  pure
    GadgetContext
      { contextGizmoName = gizmoName g,
        contextGizmoRoot = gizmoRoot g,
        contextGadgetName = gadgetName gadget,
        contextGadgetRoot = gadgetRoot gadget,
        contextCabalProject = gadgetCabalProject gadget,
        contextEffectiveCabalProject = gadgetCabalProject gadget ++ ".gizmo",
        contextOwnedRoots = [gadgetRoot gadget],
        contextOwnBinPaths = map exposedBinPath (gadgetExposedBins gadget),
        contextJunctionLibraryPaths = planLibraryPaths plan,
        contextJunctionBinSurface = planBinPaths plan
      }

renderGadgetContext :: GadgetContext -> String
renderGadgetContext c =
  unlines $
    [ "gizmo: " ++ unGizmoName (contextGizmoName c),
      "gizmo-root: " ++ contextGizmoRoot c,
      "gadget: " ++ unGadgetName (contextGadgetName c),
      "gadget-root: " ++ contextGadgetRoot c,
      "cabal-project: " ++ contextCabalProject c,
      "effective-cabal-project: " ++ contextEffectiveCabalProject c,
      "owned-roots [owned, writable]:"
    ]
      ++ map ("  - " ++) (contextOwnedRoots c)
      ++ ["own-bin-surfaces [owned, writable]:"]
      ++ map ("  - " ++) (contextOwnBinPaths c)
      ++ ["junction-library-paths [use-only, discovered]:"]
      ++ map ("  - " ++) (contextJunctionLibraryPaths c)
      ++ ["junction-bin-surfaces [use-only, discovered]:"]
      ++ map ("  - " ++) (contextJunctionBinSurface c)
      ++ ["access: owned surfaces are writable by this gadget; junctioned surfaces are discover/use only. Editing a provider requires a forks lane (operations-hs)."]

guardOwnedPath :: GadgetContext -> FilePath -> Either String FilePath
guardOwnedPath c requested =
  if hasParentTraversal requested
    then Left ("path is outside gadget owned roots: " ++ requested)
    else
      let candidate =
            normalise
              ( if isAbsolute requested
                  then requested
                  else contextGadgetRoot c </> requested
              )
       in if isInsideAny (contextOwnedRoots c) candidate
            then Right candidate
            else Left ("path is outside gadget owned roots: " ++ requested)

-- | Whether a path is a legitimate destination for moving source into.
--
-- A gadget may place code in its own roots, and in any package it junctions to.
-- Anything else crosses a gizmo boundary that was never declared, which is the
-- separation unjunctioned gizmos exist to enforce: packages may move freely
-- between gadgets that are connected, and not at all between ones that are not.
-- Only this layer can decide it, because only this layer holds the junction plan.
guardReachablePath :: GadgetContext -> FilePath -> Either String FilePath
guardReachablePath c requested =
  if hasParentTraversal requested
    then Left (unreachable requested)
    else
      let candidate =
            normalise
              ( if isAbsolute requested
                  then requested
                  else contextGadgetRoot c </> requested
              )
          reachable = contextOwnedRoots c ++ contextJunctionLibraryPaths c
       in if isInsideAny reachable candidate
            then Right candidate
            else Left (unreachable candidate)
  where
    unreachable path =
      "destination is not reachable from gadget "
        ++ unGadgetName (contextGadgetName c)
        ++ ": "
        ++ path
        ++ "\n  a package may only move between junctioned gadgets"

isInsideAny :: [FilePath] -> FilePath -> Bool
isInsideAny roots path = any (`isInside` path) roots

isInside :: FilePath -> FilePath -> Bool
isInside root path =
  let r = normalise root
      p = normalise path
   in p == r || (r ++ "\\") `prefixOf` p || (r ++ "/") `prefixOf` p

prefixOf :: String -> String -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (x : xs) (y : ys) = x == y && prefixOf xs ys

hasParentTraversal :: FilePath -> Bool
hasParentTraversal path = ".." `elem` splitPathParts path

splitPathParts :: FilePath -> [String]
splitPathParts [] = []
splitPathParts xs =
  let (a, b) = break (`elem` ['/', '\\']) xs
   in a : case b of
        [] -> []
        (_ : rest) -> splitPathParts rest
