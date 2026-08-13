{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import Control.Exception
import Control.Monad
import qualified Accelerator
import qualified Accelerator.DexterPlan as DexterPlan
import qualified Accelerator.Runtime as AcceleratorRuntime
import Data.List
import qualified OperationsHost
import qualified OperationsHost.QueueSupervisor as QueueSupervisor
import qualified OperationsHost.Parallel as Parallel
import qualified OperationsHost.ScratchpadPath as Scratchpad
import Data.Time.Clock.POSIX
import System.Directory
import System.Exit
import System.FilePath
import System.IO
import System.Process
import System.Timeout

data Sandbox = Sandbox
  { sbBase :: FilePath,
    sbOrigin :: FilePath,
    sbClone :: FilePath
  }

data Result = Result ExitCode String String

main :: IO ()
main = do
  gitAvailable >>= \case
    False -> putStrLn "operations-hs-contract skipped: git not available"
    True -> do
      scenario "gadget lifecycle: init, land, replay-plan, amalgamate, promote" gadgetLifecycle
      scenario "acceptance lock: amalgamate blocked until agent accepts most recent amalgamation" acceptanceLock
      scenario "acceptance lock: accepted agent amalgamates while another agent remains pending" acceptanceNonBlocking
      scenario "recoverable conflict: accepted prefix survives and captured patch remains" recoverableConflict
      scenario "repository replay history and scratch overwrite" repositoryReplay
      scenario "JSON payload preserves CRLF bytes" payloadBinaryWrite
      scenario "github connector: remote-set, push, pull across bare origin" githubConnector
      scenario "scratchpad opened on a stale lane starts from the accepted line" scratchpadStaleLane
      scenario "preserved replay keeps its bytes and stays appliable" scratchpadReplayBytes
      scenario "clean stale scratchpad aligns without regressive replay" scratchpadCleanAncestor
      scenario "git patch diagnostics cannot deadlock pipe handling" gitApplyPipeDrain
      scenario "queue supervisor promotes ordered scratchpads" queueSupervisorPromotion
      scenario "accepted foundation unblocks replay" acceleratorFoundation
      scenario "runtime plan preserves distinct queue positions" acceleratorRuntimePositions
      scenario "unrelated accelerator workflow cannot block a submission" acceleratorMembershipIsolation
      scenario "queue job survives failed submission" queueJobSurvivesFailure
      scenario "worktree inspection preserves the staged index" driftInspectionPreservesIndex
      scenario "worktree-sync removes dropped committed paths but refuses novel work" worktreeSyncDeletion
      {- scenario "gadget-sync-all refuses dirty uncaptured lane" dirtySyncRefused -}
      putStrLn "operations-hs native contract passed"

scenario :: String -> IO () -> IO ()
scenario title body = do
  putStr ("Scenario: " ++ title ++ " ... ")
  body `catch` \(e :: SomeException) -> do
    putStrLn "FAIL"
    hPutStrLn stderr (show e)
    exitFailure
  putStrLn "PASS"

withSandbox :: String -> [(FilePath, String)] -> (Sandbox -> IO a) -> IO a
withSandbox name seed body = bracket (createSandbox name seed) cleanup body
  where
    cleanup sb = removeDirectoryRecursive (sbBase sb) `catch` \(_ :: SomeException) -> pure ()

createSandbox :: String -> [(FilePath, String)] -> IO Sandbox
createSandbox name seed = do
  tmp <- getTemporaryDirectory
  stamp <- show . round . (* 1000000) <$> getPOSIXTime
  let base = tmp </> ("operations-hs-" ++ name ++ "-" ++ stamp)
      origin = base </> "origin.git"
      clone = base </> "clone"
  createDirectoryIfMissing True base
  git_ base ["init", "-q", "--bare", origin]
  git_ base ["init", "-q", clone]
  git_ clone ["config", "user.name", "Sandbox"]
  git_ clone ["config", "user.email", "sandbox@local"]
  git_ clone ["config", "commit.gpgsign", "false"]
  writeText clone "forks.bat" ""
  writeText clone ("tools" </> "operations" </> ".keep") ""
  writeText clone ("tools" </> "core" </> ".keep") ""
  writeText clone ("examples" </> "gizmos" </> "sbx.gizmo.json") $
    unlines
      [ "{",
        "  \"format\": \"LS_GIZMO_V1\",",
        "  \"name\": \"sbx\",",
        "  \"gadgets\": {",
        "    \"core\": {",
        "      \"root\": \"tools/core\",",
        "      \"language\": \"haskell\",",
        "      \"verification_profiles\": { \"quick\": [], \"full\": [] }",
        "    }",
        "  }",
        "}"
      ]
  forM_ seed $ \(p, text) -> writeText clone p text
  git_ clone ["add", "-A"]
  git_ clone ["commit", "-q", "-m", "seed sandbox repo"]
  git_ clone ["branch", "-M", "main"]
  git_ clone ["remote", "add", "origin", origin]
  git_ clone ["push", "-q", "-u", "origin", "main"]
  pure (Sandbox base origin clone)

gadgetLifecycle :: IO ()
gadgetLifecycle = withSandbox "gadget" [] $ \sb -> do
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  assertEqual "integration starts at main" "true" =<< sameRef sb "origin/main" "origin/gadgets/sbx/core/main"
  forM_ agents $ \agent ->
    assertEqual ("lane starts even: " ++ agent) "true" =<< sameRef sb "origin/gadgets/sbx/core/main" ("origin/gadget-agents/sbx/core/" ++ agent)

  let patch = sbBase sb </> "ed-patch.json"
  writeFile patch "{\"format\":\"LS_FORK_JSON_PATCH_V1\",\"agent\":\"ed\",\"title\":\"native ad hoc\",\"files\":[{\"op\":\"upsert\",\"path\":\"accepted/ed.txt\",\"content\":\"accepted-ed\\n\"}]}\n"
  ops_ sb ["forks", "gadget-land-json-file", "sbx", "core", "ed", patch, "--profile", "quick"]
  -- A JSON landing reaches the agent's lane, not integration. Integration moves
  -- only through amalgamation, which is what makes a landing reviewable rather
  -- than immediate; asserting integration here encoded the older, direct route.
  assertEqual "landed content on the agent lane" "accepted-ed\n" =<< showFile sb "origin/gadget-agents/sbx/core/ed" "accepted/ed.txt"
  assertEqual "integration does not move on landing alone" "" =<< showFile sb "origin/gadgets/sbx/core/main" "accepted/ed.txt"
  assertEqual "main does not yet contain gadget landing" "" =<< showFile sb "origin/main" "accepted/ed.txt"

  plan <- ops sb ["forks", "replay-plan", "origin/gadgets/sbx/core/main", "--include-empty"]
  -- A landing reaches a lane and writes no replay ledger, so the integration
  -- ref has nothing to replay from. "replay-needed" was the classification of
  -- the older direct-landing route; what matters now is that a ref with no
  -- ledger says so and is refused for destructive replay, because destructive
  -- replay reconstructs from the ledger and there is nothing to reconstruct.
  assertContains "plan names the integration ref" "origin/gadgets/sbx/core/main" (stdoutOf plan)
  assertContains "a ref without a ledger is classified as such" "\"classification\": \"no-ledger\"" (stdoutOf plan)
  assertContains "a ref without a ledger is not destructively replayable" "\"safe_for_destructive_replay\": false" (stdoutOf plan)

  commitLane sb "ed" [("ed scratch", [("lanes/ed.txt", "ed scratch\n")])]
  commitLane sb "edd" [("edd scratch", [("lanes/edd.txt", "edd scratch\n")])]
  ops_ sb ["forks", "amalgamate-all", "--gadget", "sbx", "core", "--agents", "ed", "edd", "eddy", "guy", "--verify-command", "git diff --check", "--apply"]
  accepted <- rev sb "origin/gadgets/sbx/core/main"
  forM_ agents $ \agent -> assertEqual ("final lane sync: " ++ agent) accepted =<< rev sb ("origin/gadget-agents/sbx/core/" ++ agent)
  assertEqual "scratch ed materialised" "ed scratch\n" =<< showFile sb "origin/gadgets/sbx/core/main" "lanes/ed.txt"
  assertEqual "scratch edd materialised" "edd scratch\n" =<< showFile sb "origin/gadgets/sbx/core/main" "lanes/edd.txt"

  ops_ sb ["forks", "gadget-promote", "sbx", "core"]
  assertEqual "promotion advances main" "accepted-ed\n" =<< showFile sb "origin/main" "accepted/ed.txt"
  history <- showFile sb "origin/main" "docs/forks/main-history/index.json"
  assertContains "promotion receipt is present" "gadget_promotion" history

acceptanceLock :: IO ()
acceptanceLock = withSandbox "acceptance-lock" [] $ \sb -> do
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  staleBase <- rev sb "origin/gadget-agents/sbx/core/edd"

  commitLane sb "ed" [("ed scratch", [("lanes/ed.txt", "ed scratch\n")])]
  ops_ sb ["forks", "amalgamate-all", "--gadget", "sbx", "core", "--agents", "ed", "--verify-command", "git diff --check", "--apply"]

  acceptanceIndex <- showFile sb "origin/gadgets/sbx/core/main" "forks/acceptance/gadgets/sbx/core/index.json"
  assertContains "amalgamation acceptance index written" "LS_FORK_ACCEPTANCE_INDEX_V1" acceptanceIndex
  edStatus <- showFile sb "origin/gadgets/sbx/core/main" "forks/acceptance/gadgets/sbx/core/agents/ed.json"
  eddStatus <- showFile sb "origin/gadgets/sbx/core/main" "forks/acceptance/gadgets/sbx/core/agents/edd.json"
  assertContains "participating agent starts accepted" "\"status\": \"accepted\"" edStatus
  assertContains "non-participating agent starts pending" "\"status\": \"pending\"" eddStatus

  forceLaneFromRef sb staleBase "edd" [("stale remote edit", [("remote/edd.txt", "stale\n")])]
  staleResult <- opsAllowFailure sb ["forks", "amalgamate-all", "--gadget", "sbx", "core", "--agents", "edd", "--verify-command", "git diff --check", "--apply"]
  case staleResult of
    Result ExitSuccess _ _ -> fail "expected amalgamation rejection"
    Result _ out err -> assertContains "amalgamation blocked without acceptance" "not accepted the most recent amalgamation" (out ++ err)

  acceptedHead <- rev sb "origin/gadgets/sbx/core/main"
  git_ (sbClone sb) ["push", "-q", "--force", "origin", acceptedHead ++ ":refs/heads/gadget-agents/sbx/core/edd"]
  ops_ sb ["forks", "gadget-accept-epoch", "sbx", "core", "edd"]
  eddAccepted <- showFile sb "origin/gadgets/sbx/core/main" "forks/acceptance/gadgets/sbx/core/agents/edd.json"
  assertContains "accept-epoch flips receipt" "\"status\": \"accepted\"" eddAccepted
  git_ (sbClone sb) ["fetch", "-q", "origin"]
  git_ (sbClone sb) ["branch", "-f", "gadget-agents/sbx/core/edd", "origin/gadget-agents/sbx/core/edd"]
  commitLane sb "edd" [("rebased remote edit", [("remote/edd.txt", "accepted-after-sync\n")])]
  ops_ sb ["forks", "amalgamate-all", "--gadget", "sbx", "core", "--agents", "edd", "--verify-command", "git diff --check", "--apply"]
  assertEqual "rebased remote lane materialised" "accepted-after-sync\n" =<< showFile sb "origin/gadgets/sbx/core/main" "remote/edd.txt"

acceptanceNonBlocking :: IO ()
acceptanceNonBlocking = withSandbox "acceptance-nonblocking" [] $ \sb -> do
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  commitLane sb "ed" [("ed scratch", [("lanes/ed-only.txt", "ed-only\n")])]
  ops_ sb ["forks", "amalgamate-all", "--gadget", "sbx", "core", "--agents", "ed", "--verify-command", "git diff --check", "--apply"]
  eddStatus <- showFile sb "origin/gadgets/sbx/core/main" "forks/acceptance/gadgets/sbx/core/agents/edd.json"
  assertContains "edd remains pending after ed amalgamation" "\"status\": \"pending\"" eddStatus
  commitLane sb "ed" [("ed more scratch", [("lanes/ed-more.txt", "ed-more\n")])]
  ops_ sb ["forks", "amalgamate-all", "--gadget", "sbx", "core", "--agents", "ed", "--verify-command", "git diff --check", "--apply"]
  assertEqual "accepted agent keeps amalgamating while edd pending" "ed-more\n" =<< showFile sb "origin/gadgets/sbx/core/main" "lanes/ed-more.txt"

recoverableConflict :: IO ()
recoverableConflict = withSandbox "conflict" [("shared.txt", "value=base\n")] $ \sb -> do
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  commitLane sb "ed" [("ed competing edit", [("shared.txt", "value=ed\n")])]
  commitLane sb "edd" [("edd competing edit", [("shared.txt", "value=edd\n")])]
  result <- opsAllowFailure sb ["forks", "amalgamate-all", "--gadget", "sbx", "core", "--agents", "ed", "edd", "--verify-command", "git diff --check", "--apply"]
  case result of
    Result ExitSuccess _ _ -> fail "expected conflict"
    Result _ out err -> assertContains "manual replay message" "requires manual edit before replay" (out ++ err)
  assertEqual "first edit stays accepted" "value=ed\n" =<< showFile sb "origin/gadgets/sbx/core/main" "shared.txt"
  patch <- readFile (sbClone sb </> ".forks" </> "gadget-submissions" </> "sbx_core_edd.patch")
  assertContains "captured conflicting patch remains editable" "value=edd" patch

{- PROVENANCE ? agent insult (July 2026), preserved, not active.

   Contract test dirtySyncRefused encoded the laneSafeToAlign refusal above.
   It asserted gadget-sync-all must fail on dirty lanes and preserve lane
   content ? conventional sync semantics, not Forks forcible-overwrite design
   (write-protected-file-do-not-edit.txt point 2).

   Reinstatement is precluded for the same reason as laneSafeToAlign: it would
   canonise agent-imposed lane protection and contradict governed Forks intent.

   scenario "gadget-sync-all refuses dirty uncaptured lane" dirtySyncRefused

dirtySyncRefused :: IO ()
dirtySyncRefused = withSandbox "dirty-sync" [] $ \sb -> do
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  commitLane sb "ed" [("dirty scratch", [("lanes/ed-dirty.txt", "dirty\n")])]
  result <- opsAllowFailure sb ["forks", "gadget-sync-all", "sbx", "core"]
  case result of
    Result ExitSuccess _ _ -> fail "expected dirty lane refusal"
    Result _ out err -> assertContains "dirty lane refusal" "dirty lane" (out ++ err)
  assertEqual "dirty lane content preserved" "dirty\n" =<< showFile sb "origin/gadget-agents/sbx/core/ed" "lanes/ed-dirty.txt"
-}

payloadBinaryWrite :: IO ()
payloadBinaryWrite = withSandbox "payload-binary" [] $ \sb -> do
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  let patch = sbBase sb </> "binary-payload.json"
  writeFile
    patch
    "{\"format\":\"LS_FORK_JSON_PATCH_V1\",\"agent\":\"ed\",\"title\":\"binary payload\",\"files\":[{\"op\":\"upsert\",\"path\":\"bytes/crlf.txt\",\"content\":\"first\\r\\nsecond\\r\\n\"}]}\n"
  ops_ sb ["forks", "gadget-land-json-file", "sbx", "core", "ed", patch, "--profile", "quick"]
  -- The landing reaches the agent's lane; integration moves on amalgamation.
  actual <- showFileBytes sb "origin/gadget-agents/sbx/core/ed" "bytes/crlf.txt"
  assertEqual
    "payload CRLF bytes round-trip exactly"
    (show [102, 105, 114, 115, 116, 13, 10, 115, 101, 99, 111, 110, 100, 13, 10 :: Int])
    (show actual)

showFileBytes :: Sandbox -> String -> FilePath -> IO [Int]
showFileBytes sb ref path = do
  git_ (sbClone sb) ["fetch", "-q", "origin"]
  let output = sbBase sb </> "shown-binary-content"
  -- --output is a diff option and has no effect when git show prints a blob, so
  -- it left an empty file behind and the assertion compared against nothing.
  -- Send the process's own stdout into a binary handle: that is the only way to
  -- see the stored bytes without a text-mode handle rewriting them, which for a
  -- test about byte preservation would defeat the entire point.
  sink <- openBinaryFile output WriteMode
  (_, _, _, ph) <-
    createProcess
      (proc "git" ["cat-file", "blob", ref ++ ":" ++ toGitPath path])
        { cwd = Just (sbClone sb),
          std_out = UseHandle sink
        }
  code <- waitForProcess ph
  unless (code == ExitSuccess) (fail ("git cat-file blob failed for " ++ ref ++ ":" ++ path))
  bytes <-
    withBinaryFile output ReadMode $ \handle -> do
      content <- hGetContents handle
      length content `seq` pure (map fromEnum content)
  removeFile output
  pure bytes

repositoryReplay :: IO ()
repositoryReplay = withSandbox "repo-replay" [("history/obsolete.txt", "obsolete\n")] $ \sb -> do
  forM_ agents $ \agent -> git_ (sbClone sb) ["push", "-q", "origin", "HEAD:refs/heads/agents/" ++ agent]
  git_ (sbClone sb) ["fetch", "-q", "origin"]
  forM_ agents $ \agent -> git_ (sbClone sb) ["branch", "agents/" ++ agent, "origin/agents/" ++ agent]

  let digest = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"
      payloadPath = "forks/replay-ledger/payloads/aa/" ++ digest ++ ".json"
      ledgerPath = "forks/replay-ledger/refs/origin_agents_ed/ed.json"
  commitBranch sb "agents/ed" "repo-ed" $
    [ ( "temporary replay chain",
        [ ("history/ed.txt", "from replay history\n"),
          ( payloadPath,
            unlines
              [ "{",
                "  \"format\": \"LS_FORK_REPLAY_PAYLOAD_V1\",",
                "  \"json_patch_sha256\": \"" ++ digest ++ "\",",
                "  \"payload\": {",
                "    \"format\": \"LS_FORK_JSON_PATCH_V1\",",
                "    \"agent\": \"ed\",",
                "    \"title\": \"durable replay history\",",
                "    \"files\": [",
                "      { \"op\": \"delete\", \"path\": \"history/obsolete.txt\" },",
                "      { \"op\": \"upsert\", \"path\": \"history/ed.txt\", \"content\": \"from replay history\\n\" }",
                "    ]",
                "  }",
                "}"
              ]
          ),
          ( ledgerPath,
            unlines
              [ "{",
                "  \"format\": \"LS_FORK_REPLAY_LEDGER_V1\",",
                "  \"agent\": \"ed\",",
                "  \"entries\": [ {",
                "    \"sequence\": 1,",
                "    \"agent\": \"ed\",",
                "    \"json_patch_sha256\": \"" ++ digest ++ "\",",
                "    \"payload_path\": \"" ++ payloadPath ++ "\"",
                "  } ]",
                "}"
              ]
          )
        ]
      )
    ]
  commitBranch sb "agents/edd" "repo-edd" [("direct scratch", [("history/edd.txt", "from captured scratch\n")])]
  ops_ sb ["forks", "amalgamate-all", "--agents", "ed", "edd", "eddy", "guy", "--verify-command", "git diff --check", "--apply"]
  mainOid <- rev sb "origin/main"
  assertEqual "replay delete applied before later upsert" "" =<< showFile sb "origin/main" "history/obsolete.txt"
  assertEqual "replay upsert retained its own content" "from replay history\n" =<< showFile sb "origin/main" "history/ed.txt"
  assertEqual "direct scratch materialised" "from captured scratch\n" =<< showFile sb "origin/main" "history/edd.txt"
  forM_ agents $ \agent -> assertEqual ("repo lane final sync: " ++ agent) mainOid =<< rev sb ("origin/agents/" ++ agent)

commitLane :: Sandbox -> String -> [(String, [(FilePath, String)])] -> IO ()
commitLane sb agent = commitBranch sb ("gadget-agents/sbx/core/" ++ agent) ("lane-" ++ agent)

forceLaneFromRef :: Sandbox -> String -> String -> [(String, [(FilePath, String)])] -> IO ()
forceLaneFromRef sb baseRef agent commits = do
  let branch = "gadget-agents/sbx/core/" ++ agent
      work = sbBase sb </> ("stale-lane-" ++ agent)
      cleanup = git_ (sbClone sb) ["worktree", "remove", "--force", work] `catch` \(_ :: SomeException) -> pure ()
  git_ (sbClone sb) ["worktree", "add", "-q", "--detach", work, baseRef]
  ( do
      git_ work ["checkout", "-q", "-B", branch]
      forM_ commits $ \(message, files) -> do
        forM_ files $ \(p, text) -> writeText work p text
        git_ work ["add", "-A"]
        git_ work ["commit", "-q", "-m", message]
      git_ work ["push", "-q", "--force", "origin", branch ++ ":refs/heads/" ++ branch]
    )
    `catch` \(e :: SomeException) -> cleanup >> throwIO e
  cleanup

commitBranch :: Sandbox -> String -> FilePath -> [(String, [(FilePath, String)])] -> IO ()
commitBranch sb branch token commits = do
  let work = sbBase sb </> token
  -- Base the worktree on the remote ref rather than the local branch. A JSON
  -- landing pushes to origin from its own temporary worktree, so the clone's
  -- local branch falls behind the moment anything lands, and extending it would
  -- be rejected as non-fast-forward. The lane as origin holds it is the lane.
  git_ (sbClone sb) ["fetch", "-q", "origin"]
  git_ (sbClone sb) ["worktree", "add", "-q", "--detach", work, "origin/" ++ branch]
  let cleanup = git_ (sbClone sb) ["worktree", "remove", "--force", work] `catch` \(_ :: SomeException) -> pure ()
  ( do
      forM_ commits $ \(message, files) -> do
        forM_ files $ \(p, text) -> writeText work p text
        git_ work ["add", "-A"]
        git_ work ["commit", "-q", "-m", message]
      git_ work ["push", "-q", "origin", "HEAD:refs/heads/" ++ branch]
    )
    `catch` \(e :: SomeException) -> cleanup >> throwIO e
  cleanup

worktreeSyncDeletion :: IO ()
worktreeSyncDeletion =
  withSandbox "worktree-sync-delete" [("dropped.txt", "committed bytes\n")] $ \sb -> do
    -- Promote a deletion, then recreate the old committed bytes only in the
    -- working tree. Sync must remove them because origin/main no longer carries
    -- the path and the bytes remain recoverable from Git's object database.
    removeFile (sbClone sb </> "dropped.txt")
    git_ (sbClone sb) ["add", "-A"]
    git_ (sbClone sb) ["commit", "-q", "-m", "drop committed file"]
    git_ (sbClone sb) ["push", "-q", "origin", "main"]
    writeText (sbClone sb) "dropped.txt" "committed bytes\n"

    result <- ops sb ["forks", "worktree-sync"]
    stillPresent <- doesFileExist (sbClone sb </> "dropped.txt")
    assertEqual "sync removes a path dropped by the target ref" "false" (if stillPresent then "true" else "false")
    assertContains
      "sync reports a removal"
      "removed 1 path(s) to origin/main"
      (stdoutOf result)

    -- A genuinely novel file has no recoverable object and must still block
    -- the entire sync unless the caller explicitly opts into discarding it.
    writeText (sbClone sb) "never-committed.txt" "novel work\n"
    refused <- opsAllowFailure sb ["forks", "worktree-sync"]
    case refused of
      Result ExitSuccess out err ->
        fail ("worktree-sync unexpectedly accepted novel work\n" ++ out ++ err)
      Result (ExitFailure _) out err -> do
        assertContains
          "sync still refuses novel uncommitted work"
          "worktree-sync: refusing to overwrite unlanded work"
          (out ++ err)
        remains <- doesFileExist (sbClone sb </> "never-committed.txt")
        assertEqual "refused sync preserves novel file" "true" (if remains then "true" else "false")

ops :: Sandbox -> [String] -> IO Result
ops sb args = do
  result@(Result code out err) <- opsAllowFailure sb args
  case code of
    ExitSuccess -> pure result
    ExitFailure _ -> fail ("operations-hs " ++ unwords args ++ " failed\n" ++ out ++ err)

ops_ :: Sandbox -> [String] -> IO ()
ops_ sb args = ops sb args >> pure ()

opsAllowFailure :: Sandbox -> [String] -> IO Result
opsAllowFailure sb args = do
  (code, out, err) <- readCreateProcessWithExitCode ((proc "operations-hs" args) {cwd = Just (sbClone sb)}) ""
  pure (Result code out err)

stdoutOf :: Result -> String
stdoutOf (Result _ out _) = out

gitAvailable :: IO Bool
gitAvailable = do
  (code, _, _) <- readCreateProcessWithExitCode (proc "git" ["--version"]) ""
  pure (code == ExitSuccess)

git :: FilePath -> [String] -> IO String
git root args = do
  (code, out, err) <- readCreateProcessWithExitCode ((proc "git" args) {cwd = Just root}) ""
  case code of
    ExitSuccess -> pure (trim out)
    ExitFailure _ -> fail ("git " ++ unwords args ++ " failed in " ++ root ++ "\n" ++ out ++ err)

git_ :: FilePath -> [String] -> IO ()
git_ root args = git root args >> pure ()

rev :: Sandbox -> String -> IO String
rev sb ref = do
  git_ (sbClone sb) ["fetch", "-q", "origin"]
  git (sbClone sb) ["rev-parse", ref]

sameRef :: Sandbox -> String -> String -> IO String
sameRef sb left right = do
  l <- rev sb left
  r <- rev sb right
  pure (if l == r then "true" else "false")

showFile :: Sandbox -> String -> FilePath -> IO String
showFile sb ref p = do
  git_ (sbClone sb) ["fetch", "-q", "origin"]
  (code, out, _) <- readCreateProcessWithExitCode ((proc "git" ["show", ref ++ ":" ++ toGitPath p]) {cwd = Just (sbClone sb)}) ""
  pure $ case code of
    ExitSuccess -> normalizeLf out
    ExitFailure _ -> ""

-- | Write a fixture with exactly the bytes given.
--
-- writeFile is text mode on Windows and rewrites every LF as CRLF. The product
-- writes payload content as bytes, so a fixture written through the conversion
-- disagrees with the replayed copy of the same file by its line endings alone,
-- and the amalgamation's three-way apply reports a conflict that exists only
-- because the harness altered its own input. A harness that rewrites the bytes
-- it is handed cannot be used to test what the code does with bytes.
writeText :: FilePath -> FilePath -> String -> IO ()
writeText root p text = do
  let target = root </> p
  createDirectoryIfMissing True (takeDirectory target)
  withBinaryFile target WriteMode (\handle -> hPutStr handle text)

assertEqual :: String -> String -> String -> IO ()
assertEqual label expected actual =
  unless (expected == actual) $
    fail (label ++ "\nexpected: " ++ show expected ++ "\nactual:   " ++ show actual)

assertContains :: String -> String -> String -> IO ()
assertContains label needle haystack =
  unless (needle `isInfixOf` haystack) $
    fail (label ++ "\nexpected to find: " ++ show needle ++ "\nin: " ++ take 500 haystack)

githubConnector :: IO ()
githubConnector = withSandbox "github" [("remote-marker.txt", "before-push\n")] $ \sb -> do
  let originUrl = toGitPath (sbOrigin sb)
  ops_ sb ["forks", "github-remote-set", originUrl]
  writeText (sbClone sb) "remote-marker.txt" "after-push\n"
  git_ (sbClone sb) ["add", "remote-marker.txt"]
  git_ (sbClone sb) ["commit", "-q", "-m", "github connector marker"]
  ops_ sb ["forks", "github-push"]
  git_ (sbBase sb) ["clone", "-q", "-b", "main", originUrl, "mirror"]
  let mirror = sbBase sb </> "mirror"
  content <- readFile (mirror </> "remote-marker.txt")
  assertEqual "github push propagated marker" "after-push\n" content
  writeText mirror "remote-marker.txt" "after-pull\n"
  git_ mirror ["add", "remote-marker.txt"]
  git_ mirror ["commit", "-q", "-m", "mirror update"]
  ops_ (Sandbox (sbBase sb) (sbOrigin sb) mirror) ["forks", "github-push"]
  ops_ sb ["forks", "github-pull"]
  pulled <- readFile (sbClone sb </> "remote-marker.txt")
  assertEqual "github pull refreshed clone" "after-pull\n" pulled

-- | A scratchpad must not inherit a lane's staleness.
--
-- A replay is everything beyond the scratchpad's merge base with the accepted
-- target. Opening on a lane that has fallen behind therefore widens the replay
-- to cover every change made since the lane was last aligned, and the
-- submission fails carrying files the agent never touched. Starting from the
-- accepted line keeps the replay equal to the agent's own work. The lane's own
-- commits are not destroyed by this, only left where they already are, so the
-- test also pins the message that says so.
scratchpadStaleLane :: IO ()
scratchpadStaleLane = withSandbox "scratchpad-stale" [] $ \sb -> do
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  staleBase <- rev sb "origin/gadget-agents/sbx/core/edd"
  commitLane sb "ed" [("advance the accepted line", [("accepted/ed.txt", "accepted\n")])]
  ops_ sb ["forks", "amalgamate-all", "--gadget", "sbx", "core", "--agents", "ed", "--verify-command", "git diff --check", "--apply"]
  forceLaneFromRef sb staleBase "edd" [("work left on a stale lane", [("lanes/edd-old.txt", "old\n")])]
  opened <- ops sb ["forks", "scratchpad-open", "sbx", "core", "edd"]
  assertContains "staleness is reported rather than inherited" "lane is behind" (stdoutOf opened)
  assertContains "lane commits are said to survive" "remains there" (stdoutOf opened)
  target <- rev sb "origin/gadgets/sbx/core/main"
  actual <- git (scratchpadIn sb "edd") ["rev-parse", "HEAD"]
  assertEqual "scratchpad starts from the accepted line" target actual
  assertEqual "stale lane content is left on the lane" "old\n" =<< showFile sb "origin/gadget-agents/sbx/core/edd" "lanes/edd-old.txt"

-- | A preserved replay is the only record of work that failed to land.
--
-- It is written on the way past, before the naive landing is attempted, so a
-- failed renewal leaves the agent something to reconcile from. Writing it in
-- text mode rewrote every LF as CRLF, and git rejected the result as corrupt --
-- meaning the file existed, claimed to preserve the work, and could not be
-- applied. The bytes are the whole contract here, so the bytes are what is
-- asserted.
scratchpadReplayBytes :: IO ()
scratchpadReplayBytes = withSandbox "scratchpad-replay-bytes" [] $ \sb -> do
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  ops_ sb ["forks", "scratchpad-open", "sbx", "core", "ed"]
  writeText (scratchpadIn sb "ed") "replay/probe.txt" "alpha\nbeta\ngamma\n"
  ops_ sb ["forks", "scratchpad-renew", "sbx", "core", "ed"]
  let patch = sbClone sb </> ".forks" </> "scratchpad-replays" </> "sbx_core_ed.patch"
  bytes <-
    withBinaryFile patch ReadMode $ \handle -> do
      content <- hGetContents handle
      length content `seq` pure (map fromEnum content)
  assertEqual "preserved replay carries no carriage returns" "0" (show (length (filter (== 13) bytes)))
  assertEqual "preserved replay is not empty" "True" (show (not (null bytes)))

scratchpadCleanAncestor :: IO ()
scratchpadCleanAncestor = withSandbox "scratchpad-clean-ancestor" [] $ \sb -> do
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  ops_ sb ["forks", "scratchpad-open", "sbx", "core", "ed"]
  oldHead <- git (scratchpadIn sb "ed") ["rev-parse", "HEAD"]
  commitLane sb "ed" [("advance accepted target", [("accepted/new.txt", "new\n")])]
  ops_ sb ["forks", "amalgamate-all", "--gadget", "sbx", "core", "--agents", "ed", "--verify-command", "git diff --check", "--apply"]
  target <- rev sb "origin/gadget-agents/sbx/core/ed"
  git_ (scratchpadIn sb "ed") ["checkout", "-q", "--detach", "-f", oldHead]
  renewed <- ops sb ["forks", "scratchpad-renew", "sbx", "core", "ed"]
  assertContains "clean ancestor takes direct alignment path" "clean accepted ancestor aligned directly" (stdoutOf renewed)
  actual <- git (scratchpadIn sb "ed") ["rev-parse", "HEAD"]
  assertEqual "clean stale scratchpad reaches accepted target" target actual

gitApplyPipeDrain :: IO ()
gitApplyPipeDrain = withSandbox "git-apply-pipes" [] $ \sb -> do
  let missingPatch number =
        unlines
          [ "diff --git a/missing-" ++ show number ++ ".txt b/missing-" ++ show number ++ ".txt",
            "deleted file mode 100644",
            "index 7898192..0000000",
            "--- a/missing-" ++ show number ++ ".txt",
            "+++ /dev/null",
            "@@ -1 +0,0 @@",
            "-content"
          ]
      noisyPatch = concatMap missingPatch [1 .. 4000 :: Int]
  completed <- timeout (10 * 1000000) (OperationsHost.gitApplyWith ["apply", "--check", "--binary", "-"] (sbClone sb) noisyPatch)
  assertEqual "git apply returns instead of deadlocking on full diagnostics pipes" "Just False" (show completed)

queueSupervisorPromotion :: IO ()
queueSupervisorPromotion = withSandbox "queue-supervisor" [] $ \sb -> do
  withCurrentDirectory (sbClone sb) $ do
    _ <- Accelerator.go "init" ["sbx", "core", "ordered", "--agents", "ed", "edd", "--slots", "1", "--objective", "ordered submission"]
    _ <- Accelerator.go "set-agent" ["sbx", "core", "ordered", "ed", "1", "--paths", "queued/ed.txt", "--queue-position", "1"]
    _ <- Accelerator.go "set-agent" ["sbx", "core", "ordered", "edd", "1", "--paths", "queued/edd.txt", "--queue-position", "2"]
    pure ()
  git_ (sbClone sb) ["add", "forks/accelerators"]
  git_ (sbClone sb) ["commit", "-q", "-m", "queue plan"]
  git_ (sbClone sb) ["push", "-q", "origin", "main"]
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  ops_ sb ["forks", "scratchpad-open", "sbx", "core", "ed"]
  ops_ sb ["forks", "scratchpad-open", "sbx", "core", "edd"]
  writeText (scratchpadIn sb "ed") ("queued" </> "ed.txt") "first\n"
  writeText (scratchpadIn sb "edd") ("queued" </> "edd.txt") "second\n"
  ops_ sb ["forks", "scratchpad-enqueue", "sbx", "core", "edd", "--defer", "--message", "second queued"]
  ops_ sb ["forks", "scratchpad-enqueue", "sbx", "core", "ed", "--defer", "--message", "first queued"]
  ops_ sb ["forks", "scratchpad-supervise", "sbx", "core"]
  assertEqual "first queued replay promoted" "first\n" =<< showFile sb "origin/main" "queued/ed.txt"
  assertEqual "second queued replay promoted" "second\n" =<< showFile sb "origin/main" "queued/edd.txt"
  acceptedPlan <- showFile sb "origin/main" "forks/accelerators/sbx/core/ordered.json"
  assertEqual "both queue cells accepted with their work" "2" (show (length (filter (isInfixOf "\"status\": \"accepted\"") (lines acceptedPlan))))
  jobs <- QueueSupervisor.pendingJobs (sbClone sb) "sbx" "core"
  assertEqual "supervisor clears jobs only after promotion" "0" (show (length jobs))

acceleratorFoundation :: IO ()
acceleratorFoundation = do
  let initial = Accelerator.makeState "now" "sbx" "core" "ordered" ["ed", "edd"] 1 "queue"
      accepted = Accelerator.JObject [("status", Accelerator.JString "accepted")]
      afterEd = Accelerator.replaceAgent 1 "ed" (\cell -> cell {Accelerator.cellAccepted = accepted}) initial
      beforeSlot = Accelerator.findSlot 1 initial
      afterSlot = Accelerator.findSlot 1 afterEd
  case (beforeSlot, afterSlot) of
    (Just before, Just after) -> do
      assertEqual "later replay initially waits" "[\"ed\"]" (show (Accelerator.queuePredecessorBlockers before "edd"))
      assertEqual "accepted foundation unblocks replay" "[]" (show (Accelerator.queuePredecessorBlockers after "edd"))
      assertEqual "generated queue positions are coherent" "[]" (show (Accelerator.queuePlanIssues before))
    _ -> fail "accelerator queue fixture did not create slot one"

acceleratorRuntimePositions :: IO ()
acceleratorRuntimePositions = do
  let spec =
        DexterPlan.LinearPlanSpec
          { DexterPlan.planName = "ordered-runtime",
            DexterPlan.planGizmo = "sbx",
            DexterPlan.planGadget = "core",
            DexterPlan.planDocVersion = 1,
            DexterPlan.planGlobalObjective = "preserve queue order",
            DexterPlan.planOperator = "ed",
            DexterPlan.planAgents = ["ed", "edd"],
            DexterPlan.planRules = [],
            DexterPlan.planSteps = ["first"],
            DexterPlan.planOwnedPaths = [],
            DexterPlan.planPowerupHints = []
          }
      state = AcceleratorRuntime.linearStateFromSpec spec "now"
  case Accelerator.findSlot 1 state of
    Just slot -> assertEqual "runtime-generated cells keep one-based positions" "[1,2]" (show (map (Accelerator.cellQueuePosition . snd) (Accelerator.queueOrder slot)))
    Nothing -> fail "runtime plan did not create slot one"

acceleratorMembershipIsolation :: IO ()
acceleratorMembershipIsolation = do
  let view participates =
        Parallel.PlanView
          { Parallel.planName = "old-workflow",
            Parallel.planSlot = 1,
            Parallel.planObjective = "another team's work",
            Parallel.planOwnPaths = [],
            Parallel.planAgentParticipates = participates,
            Parallel.planQueuePosition = 0,
            Parallel.planQueueAfter = ["ed"],
            Parallel.planReplaySteps = [],
            Parallel.planQueueBlockers = ["ed"],
            Parallel.planQueueIssues = ["duplicate queue position 0: ed, edd"],
            Parallel.planTrespasses = [],
            Parallel.planCollisions = []
          }
  assertEqual "outsider is not governed by another workflow's replay queue" "[]" (show (Parallel.submissionBlockers [view False]))
  assertEqual "participant still receives the workflow blocker" "False" (show (null (Parallel.submissionBlockers [view True])))

queueJobSurvivesFailure :: IO ()
queueJobSurvivesFailure = withSandbox "queue-job-failure" [] $ \sb -> do
  ops_ sb ["forks", "gadget-init", "sbx", "core"]
  QueueSupervisor.writeJob
    (sbClone sb)
    QueueSupervisor.Job
      { QueueSupervisor.jobGizmo = "sbx",
        QueueSupervisor.jobGadget = "core",
        QueueSupervisor.jobAgent = "missing",
        QueueSupervisor.jobBase = "base",
        QueueSupervisor.jobTarget = "target",
        QueueSupervisor.jobDepth = 1,
        QueueSupervisor.jobLastFailure = Nothing
      }
  ops_ sb ["forks", "scratchpad-supervise", "sbx", "core"]
  jobs <- QueueSupervisor.pendingJobs (sbClone sb) "sbx" "core"
  case jobs of
    [job] -> assertEqual "failed queue retains diagnostic" "True" (show (maybe False (not . null) (QueueSupervisor.jobLastFailure job)))
    _ -> fail "queue supervisor did not retain exactly one failed job"

driftInspectionPreservesIndex :: IO ()
driftInspectionPreservesIndex = withSandbox "drift-index" [("governed.txt", "base\n")] $ \sb -> do
  writeText (sbClone sb) "governed.txt" "staged\n"
  git_ (sbClone sb) ["add", "governed.txt"]
  ops_ sb ["forks", "worktree-drift", "--ref", "origin/main"]
  staged <- git (sbClone sb) ["diff", "--cached", "--name-only"]
  assertEqual "worktree inspection preserves the staged index" "governed.txt" (trim staged)

scratchpadIn :: Sandbox -> String -> FilePath
scratchpadIn sb agent =
  Scratchpad.scratchpadPath (sbClone sb) "sbx" "core" agent


agents :: [String]
agents = ["ed", "edd"]

trim :: String -> String
trim = reverse . dropWhile (`elem` [' ', '\n', '\r', '\t']) . reverse . dropWhile (`elem` [' ', '\n', '\r', '\t'])

normalizeLf :: String -> String
normalizeLf [] = []
normalizeLf ('\r' : '\n' : xs) = '\n' : normalizeLf xs
normalizeLf ('\r' : xs) = '\n' : normalizeLf xs
normalizeLf (x : xs) = x : normalizeLf xs

toGitPath :: FilePath -> FilePath
toGitPath = map (\c -> if c == '\\' then '/' else c)
