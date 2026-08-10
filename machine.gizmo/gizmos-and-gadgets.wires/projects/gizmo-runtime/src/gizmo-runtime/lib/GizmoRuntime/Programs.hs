module GizmoRuntime.Programs where

import GizmoRuntime.BinSurface
import GizmoRuntime.Model
import System.Directory
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType.CommandProcessor as Cmd
-- gizmos-and-gadgets.exe provisions a program by resolving it directly to the bin
-- of the gadget that owns it, then running it from there. The authority's junctions
-- say which programs a consumer may reach; nothing is linked, copied, or placed on
-- PATH. The executable stays in its owner's bin and is invoked in place.
data ProgramResolution = ProgramResolution
  { resolvedProgram :: ExeName,
    resolvedConsumer :: GadgetName,
    resolvedOwner :: GadgetName,
    resolvedPath :: FilePath,
    resolvedAccess :: Access
  }
  deriving (Eq, Show)

-- The (owner, bin-dir) pairs where a program may be provisioned for a consumer:
-- the consumer's own exposed bins first, then the providers it junctions to that
-- expose that program, in authority order.
programCandidates :: Gizmo -> GadgetName -> ExeName -> Either String [(GadgetName, FilePath)]
programCandidates g consumer p = do
  c <- lookupGadget consumer g
  let own = [(consumer, dir) | dir <- findBin c p]
  junctioned <- concat <$> mapM fromJunction relevant
  pure (own ++ junctioned)
  where
    relevant =
      [ j | j <- gizmoJunctions g, junctionConsumer j == consumer, p `elem` junctionBins j ]
    fromJunction j = do
      provider <- lookupGadget (junctionProvider j) g
      pure [(junctionProvider j, dir) | dir <- findBin provider p]

resolveProgram :: Gizmo -> GadgetName -> ExeName -> IO (Either String ProgramResolution)
resolveProgram g consumer p =
  case programCandidates g consumer p of
    Left e -> pure (Left e)
    Right [] ->
      pure (Left ("no authority grants program " ++ unExeName p ++ " to gadget " ++ unGadgetName consumer))
    Right cands -> firstExisting cands
  where
    firstExisting [] =
      pure (Left ("program " ++ unExeName p ++ " is granted to " ++ unGadgetName consumer ++ " but no executable was found in its owner bin"))
    firstExisting ((owner, dir) : rest) = do
      found <- firstFile dir (expectedProgramNames (unExeName p))
      case found of
        Just file -> pure (Right (ProgramResolution p consumer owner file (accessFor consumer owner)))
        Nothing -> firstExisting rest
    firstFile _ [] = pure Nothing
    firstFile dir (n : ns) = do
      let path = normalise (dir </> n)
      ok <- doesFileExist path
      if ok then pure (Just path) else firstFile dir ns

renderProgramResolution :: ProgramResolution -> String
renderProgramResolution r =
  unlines
    [ "program: " ++ unExeName (resolvedProgram r),
      "consumer: " ++ unGadgetName (resolvedConsumer r),
      "provisioned-from-gadget: " ++ unGadgetName (resolvedOwner r),
      "path: " ++ resolvedPath r,
      "access: " ++ renderAccess (resolvedAccess r) ++ accessNote
    ]
  where
    accessNote = case resolvedAccess r of
      Owned -> " (this gadget owns it)"
      UseOnly -> " (discovered via junction from " ++ unGadgetName (resolvedOwner r) ++ "; edit requires a forks lane)"

-- Run a resolved program in place from its owner's bin, with the working directory
-- set to the consumer gadget root so it operates on the consumer's tree.
runProgram :: FilePath -> FilePath -> [String] -> IO ExitCode
runProgram exe workdir args = do
  (_, _, _, ph) <- Cmd.createProcess (Cmd.inDirectory workdir (Cmd.proc exe args))
  Cmd.waitForProcess ph
