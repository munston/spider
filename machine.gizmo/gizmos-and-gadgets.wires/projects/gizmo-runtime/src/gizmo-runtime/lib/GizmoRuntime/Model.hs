module GizmoRuntime.Model where

import Data.List
import qualified Data.Map.Strict as M
import System.FilePath

newtype GadgetName = GadgetName {unGadgetName :: String} deriving (Eq, Ord, Show)
newtype GizmoName = GizmoName {unGizmoName :: String} deriving (Eq, Ord, Show)
newtype PackageName = PackageName {unPackageName :: String} deriving (Eq, Ord, Show)
newtype ExeName = ExeName {unExeName :: String} deriving (Eq, Ord, Show)

data Gizmo = Gizmo
  { gizmoName :: GizmoName,
    gizmoFile :: FilePath,
    gizmoRoot :: FilePath,
    gizmoImports :: M.Map String FilePath,
    gizmoGadgets :: M.Map GadgetName Gadget,
    gizmoJunctions :: [Junction],
    -- | Gadgets the collection installer establishes before it sweeps the rest.
    --
    -- Install order has two tiers: the bootstrap gadgets are built first, and
    -- everything else is then swept through a bootstrap-tier executable. A
    -- junction is a build-order edge from consumer to provider, so a bootstrap
    -- gadget may not junction to a swept one -- the provider would be built
    -- after the consumer needing it. Declared rather than inferred, because
    -- what makes a gadget bootstrap tier is that the installer says so.
    gizmoBootstrap :: [GadgetName]
  }
  deriving (Eq, Show)

data Gadget = Gadget
  { gadgetName :: GadgetName,
    gadgetRoot :: FilePath,
    gadgetCabalProject :: FilePath,
    gadgetExposedPackages :: [ExposedPackage],
    gadgetExposedBins :: [ExposedBin]
  }
  deriving (Eq, Show)

data ExposedPackage = ExposedPackage
  { exposedPackageName :: PackageName,
    exposedPackagePath :: FilePath
  }
  deriving (Eq, Show)

data ExposedBin = ExposedBin
  { exposedBinName :: ExeName,
    exposedBinPath :: FilePath
  }
  deriving (Eq, Show)

data Junction = Junction
  { junctionConsumer :: GadgetName,
    junctionProvider :: GadgetName,
    junctionLibraries :: [PackageName],
    junctionBins :: [ExeName]
  }
  deriving (Eq, Show)

data JunctionPlan = JunctionPlan
  { planConsumer :: Gadget,
    planLibraryPaths :: [FilePath],
    planBinPaths :: [FilePath],
    planMissingPackages :: [PackageName],
    planMissingBins :: [ExeName]
  }
  deriving (Eq, Show)

emptyGizmo :: FilePath -> GizmoName -> Gizmo
emptyGizmo file name = Gizmo name file (normalise (takeRoot file)) M.empty M.empty [] []

takeRoot :: FilePath -> FilePath
takeRoot p = case reverse (splitOnSlash p) of
  [] -> "."
  [_] -> "."
  (_ : rest) -> intercalate "/" (reverse rest)

splitOnSlash :: FilePath -> [FilePath]
splitOnSlash [] = []
splitOnSlash xs = let (a, b) = break (`elem` ['/', '\\']) xs in a : case b of
  [] -> []
  (_ : rest) -> splitOnSlash rest

resolveFromGizmo :: Gizmo -> FilePath -> FilePath
resolveFromGizmo g p
  | isAbsoluteish p = normalise p
  | otherwise = normalise (gizmoRoot g </> p)

isAbsoluteish :: FilePath -> Bool
isAbsoluteish ('/' : _) = True
isAbsoluteish ('\\' : _) = True
isAbsoluteish (_ : ':' : _) = True
isAbsoluteish _ = False

lookupGadget :: GadgetName -> Gizmo -> Either String Gadget
lookupGadget n g = case M.lookup n (gizmoGadgets g) of
  Just x -> Right x
  Nothing -> Left ("unknown gadget: " ++ unGadgetName n)

junctionPlanFor :: Gizmo -> GadgetName -> Either String JunctionPlan
junctionPlanFor g consumerName = do
  consumer <- lookupGadget consumerName g
  let relevant = filter ((== consumerName) . junctionConsumer) (gizmoJunctions g)
  foldl step (Right (JunctionPlan consumer [] [] [] [])) relevant
  where
    step acc j = do
      p <- acc
      provider <- lookupGadget (junctionProvider j) g
      let foundPkgs = concatMap (findPackage provider) (junctionLibraries j)
      let foundBins = concatMap (findBin provider) (junctionBins j)
      let missingPkgs = filter (not . hasPackage provider) (junctionLibraries j)
      let missingBins = filter (not . hasBin provider) (junctionBins j)
      pure
        p
          { planLibraryPaths = planLibraryPaths p ++ foundPkgs,
            planBinPaths = planBinPaths p ++ foundBins,
            planMissingPackages = planMissingPackages p ++ missingPkgs,
            planMissingBins = planMissingBins p ++ missingBins
          }

hasPackage :: Gadget -> PackageName -> Bool
hasPackage g n = any ((== n) . exposedPackageName) (gadgetExposedPackages g)

hasBin :: Gadget -> ExeName -> Bool
hasBin g n = any ((== n) . exposedBinName) (gadgetExposedBins g)

findPackage :: Gadget -> PackageName -> [FilePath]
findPackage g n = [exposedPackagePath p | p <- gadgetExposedPackages g, exposedPackageName p == n]

findBin :: Gadget -> ExeName -> [FilePath]
findBin g n = [exposedBinPath b | b <- gadgetExposedBins g, exposedBinName b == n]

-- A gadget root is a folder whose name ends in .wires. This identity, not any
-- junction, is what makes a gadget's built-in onepush addressable.
isGadgetRoot :: FilePath -> Bool
isGadgetRoot path = ".wires" `isSuffixOf` takeFileName path

-- Access class of a surface a gadget can see. A gadget may edit what it owns; a
-- surface reached through a junction is discover/use only. A junction never grants
-- edit access -- editing a provider is a forks lane (operations-hs), not a junction.
data Access = Owned | UseOnly deriving (Eq, Ord, Show)

renderAccess :: Access -> String
renderAccess Owned = "owned"
renderAccess UseOnly = "use-only"

accessFor :: GadgetName -> GadgetName -> Access
accessFor consumer owner = if consumer == owner then Owned else UseOnly
