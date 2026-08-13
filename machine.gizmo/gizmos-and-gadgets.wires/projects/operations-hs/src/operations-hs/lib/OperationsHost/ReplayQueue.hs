-- | Durable snapshots of the ordered patch queue above a scratchpad base.
--
-- Entry zero is the accepted underlay. Agent patches retain their individual
-- order above it, so renewal can identify the precise layer that no longer
-- applies instead of widening everything into one opaque diff.
module OperationsHost.ReplayQueue where

-- captureReplayQueue is the lifecycle-side producer of these entries.

import Control.Monad
import Data.Char
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

data Entry = Entry
  { entryLabel :: String,
    entryPatch :: String
  }

queueRoot :: FilePath -> String -> String -> String -> FilePath
queueRoot root gizmo gadget agent =
  root </> ".forks" </> "scratchpad-queues" </> token (gizmo ++ "_" ++ gadget ++ "_" ++ agent)

snapshotDir :: FilePath -> String -> String -> String -> String -> FilePath
snapshotDir root gizmo gadget agent target = queueRoot root gizmo gadget agent </> target

writeSnapshot :: FilePath -> String -> String -> String -> String -> String -> String -> [Entry] -> IO FilePath
writeSnapshot root gizmo gadget agent base target underlay replay = do
  let dir = snapshotDir root gizmo gadget agent target
      entries = Entry "accepted-underlay" underlay : replay
      present = [(n, entry) | (n, entry) <- zip [0 :: Int ..] entries, not (null (entryPatch entry))]
  createDirectoryIfMissing True dir
  -- A target hash can be snapshotted more than once while the top replay is
  -- edited.  Remove the old inventory first; otherwise a shorter replacement
  -- leaves stale patch files beside queue.txt and a human or recovery tool can
  -- replay bytes that the current queue no longer names.
  previous <- listDirectory dir
  forM_ previous $ \name ->
    when (takeExtension name == ".patch" || name == "queue.txt") (removeFile (dir </> name))
  forM_ present $ \(n, entry) ->
    RW.writeRaw (dir </> pad n ++ "-" ++ token (entryLabel entry) ++ ".patch") (entryPatch entry)
  RW.writeFileTextAs (dir </> "queue.txt")
    ( unlines
        ( [ "format=LS_SCRATCHPAD_REPLAY_QUEUE_V1",
            "agent=" ++ agent,
            "base=" ++ base,
            "target=" ++ target,
            "depth=" ++ show (length present)
          ]
            ++ [pad n ++ "=" ++ entryLabel entry | (n, entry) <- present]
        )
    )
  pure dir

pad :: Int -> String
pad n = replicate (4 - length shown) '0' ++ shown
  where
    shown = show n

token :: String -> String
token = map (\c -> if isAlphaNum c || c `elem` ("-_" :: String) then c else '_')
