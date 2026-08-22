-- | Process control for the collection — submodule of 'ReadWriteAndType'.
--
-- Ambient 'System.Process' is not a free capability here. Every create, wait,
-- shell, and capture goes through this module so stdin/stdout/stderr that
-- carry text always use the same encoding and newline policy as file I/O
-- ('ReadWriteAndType.prepareHandle', UTF-8//ROUNDTRIP, no translation).
--
-- Import this module instead of 'System.Process'. Prefer the text-safe
-- capture helpers when the child speaks text. Low-level process functions are
-- re-bound here (not re-exported via import/export lists or hiding — those are
-- forbidden) so call sites never import 'System.Process' directly.
--
-- CreateProcess record updates are not done at call sites: use the builders
-- 'inDirectory', 'pipeStdout', 'pipeStderr', 'pipeStdin', 'inheritStdout',
-- 'inheritStderr', 'useStdoutHandle' instead.
module ReadWriteAndType.CommandProcessor where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import qualified Control.Exception as Exception
import System.Exit
import qualified System.IO as IO
import qualified System.Process as Process
import qualified ReadWriteAndType as RW

-- ---------------------------------------------------------------------------
-- Types (aliases so call sites do not import System.Process)
-- ---------------------------------------------------------------------------

type CreateProcess = Process.CreateProcess
type ProcessHandle = Process.ProcessHandle
type StdStream = Process.StdStream
type CmdSpec = Process.CmdSpec

-- ---------------------------------------------------------------------------
-- Spec builders (re-bound, fully exported by the open module)
-- ---------------------------------------------------------------------------

proc :: FilePath -> [String] -> CreateProcess
proc = Process.proc

shell :: String -> CreateProcess
shell = Process.shell

-- | Set working directory.
inDirectory :: FilePath -> CreateProcess -> CreateProcess
inDirectory dir spec = spec {Process.cwd = Just dir}

-- | Set cwd field to the given Maybe (Nothing means process default cwd).
withCwd :: Maybe FilePath -> CreateProcess -> CreateProcess
withCwd mdir spec = spec {Process.cwd = mdir}

-- | Optional working directory (Nothing leaves the spec's cwd field unchanged).
maybeInDirectory :: Maybe FilePath -> CreateProcess -> CreateProcess
maybeInDirectory Nothing spec = spec
maybeInDirectory (Just dir) spec = inDirectory dir spec

pipeStdin :: CreateProcess -> CreateProcess
pipeStdin spec = spec {Process.std_in = Process.CreatePipe}

pipeStdout :: CreateProcess -> CreateProcess
pipeStdout spec = spec {Process.std_out = Process.CreatePipe}

pipeStderr :: CreateProcess -> CreateProcess
pipeStderr spec = spec {Process.std_err = Process.CreatePipe}

-- | Pipe stdin, stdout and stderr.
pipeAll :: CreateProcess -> CreateProcess
pipeAll = pipeStdin . pipeOutput

inheritStdin :: CreateProcess -> CreateProcess
inheritStdin spec = spec {Process.std_in = Process.Inherit}

inheritStdout :: CreateProcess -> CreateProcess
inheritStdout spec = spec {Process.std_out = Process.Inherit}

inheritStderr :: CreateProcess -> CreateProcess
inheritStderr spec = spec {Process.std_err = Process.Inherit}

useStdoutHandle :: IO.Handle -> CreateProcess -> CreateProcess
useStdoutHandle handle spec = spec {Process.std_out = Process.UseHandle handle}

useStderrHandle :: IO.Handle -> CreateProcess -> CreateProcess
useStderrHandle handle spec = spec {Process.std_err = Process.UseHandle handle}

-- | Pipe both stdout and stderr.
pipeOutput :: CreateProcess -> CreateProcess
pipeOutput = pipeStdout . pipeStderr

-- | Inherit both stdout and stderr.
inheritOutput :: CreateProcess -> CreateProcess
inheritOutput = inheritStdout . inheritStderr

-- ---------------------------------------------------------------------------
-- Create / wait / kill
-- ---------------------------------------------------------------------------

createProcess :: CreateProcess -> IO (Maybe IO.Handle, Maybe IO.Handle, Maybe IO.Handle, ProcessHandle)
createProcess = Process.createProcess

withCreateProcess ::
  CreateProcess ->
  (Maybe IO.Handle -> Maybe IO.Handle -> Maybe IO.Handle -> ProcessHandle -> IO a) ->
  IO a
withCreateProcess = Process.withCreateProcess

waitForProcess :: ProcessHandle -> IO ExitCode
waitForProcess = Process.waitForProcess

getProcessExitCode :: ProcessHandle -> IO (Maybe ExitCode)
getProcessExitCode = Process.getProcessExitCode

terminateProcess :: ProcessHandle -> IO ()
terminateProcess = Process.terminateProcess

interruptProcessGroupOf :: ProcessHandle -> IO ()
interruptProcessGroupOf = Process.interruptProcessGroupOf

cleanupProcess :: (Maybe IO.Handle, Maybe IO.Handle, Maybe IO.Handle, ProcessHandle) -> IO ()
cleanupProcess = Process.cleanupProcess
-- ---------------------------------------------------------------------------
-- Synchronous runners (prefer capture* for text under collection policy)
-- ---------------------------------------------------------------------------

readCreateProcessWithExitCode :: CreateProcess -> String -> IO (ExitCode, String, String)
readCreateProcessWithExitCode = Process.readCreateProcessWithExitCode

readProcess :: FilePath -> [String] -> String -> IO String
readProcess = Process.readProcess

readProcessWithExitCode :: FilePath -> [String] -> String -> IO (ExitCode, String, String)
readProcessWithExitCode = Process.readProcessWithExitCode

callProcess :: FilePath -> [String] -> IO ()
callProcess = Process.callProcess

callCommand :: String -> IO ()
callCommand = Process.callCommand

system :: String -> IO ExitCode
system = Process.system

spawnProcess :: FilePath -> [String] -> IO ProcessHandle
spawnProcess = Process.spawnProcess

-- ---------------------------------------------------------------------------
-- Text-safe capture (collection encoding policy on pipes)
-- ---------------------------------------------------------------------------

-- | Run @exe args@ with pipes on stdout and stderr, decoding both under the
-- collection text policy. Working directory is the process cwd.
capture :: FilePath -> [String] -> IO (ExitCode, String, String)
capture exe args = captureIn Nothing exe args

-- | Like 'capture', with optional working directory.
captureIn :: Maybe FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
captureIn mCwd exe args =
  captureProcess (pipeOutput (maybeInDirectory mCwd (proc exe args)))

-- | Run @exe args@; fail with stdout/stderr in the message unless exit is success.
-- Returns trimmed stdout on success.
run :: FilePath -> [String] -> IO String
run exe args = runIn Nothing exe args

-- | 'run' with optional working directory.
runIn :: Maybe FilePath -> FilePath -> [String] -> IO String
runIn mCwd exe args = do
  (code, out, err) <- captureIn mCwd exe args
  case code of
    ExitSuccess -> pure (RW.trimTrailing (RW.trimLine out))
    ExitFailure n ->
      fail
        ( unwords (exe : args)
            ++ " failed (exit "
            ++ show n
            ++ ")"
            ++ maybe "" (\d -> " in " ++ d) mCwd
            ++ "\n"
            ++ out
            ++ err
        )

-- | Run a shell command string with text-safe capture.
captureShell :: String -> IO (ExitCode, String, String)
captureShell command = captureShellIn Nothing command

-- | 'captureShell' with optional working directory.
captureShellIn :: Maybe FilePath -> String -> IO (ExitCode, String, String)
captureShellIn mCwd command =
  captureProcess (pipeOutput (maybeInDirectory mCwd (shell command)))

-- | Low-level capture: prepare stdout/stderr with 'RW.prepareHandle', force
-- full drain, wait for exit. Spec should already request CreatePipe on out/err.
--
-- Both pipes are drained concurrently, and that is not a refinement: draining
-- them in sequence deadlocks. Reading stdout to EOF first leaves nothing
-- serving stderr, so once the child has written one pipe buffer's worth there
-- (64K on Windows) it blocks on the write. Blocked, it never exits and never
-- closes stdout, so the read of stdout never reaches EOF and the read of
-- stderr is never started. Both sides wait forever.
--
-- The child that made this bite is @cabal build@: GHC sends warnings and
-- errors to stderr, and a cold rebuild produces far more than 64K of them,
-- which is why the hang looked like it depended on how much needed
-- recompiling. Nothing about the ordering is safe at any output volume -- a
-- quiet child merely fits inside the buffer.
--
-- 'forkIO' only genuinely runs alongside a blocking pipe read when the RTS is
-- threaded, so every executable that reaches this function is built with
-- -threaded. On the single-threaded Windows RTS a blocking read holds the
-- whole capability and this would degenerate back into the sequential drain.
captureProcess :: CreateProcess -> IO (ExitCode, String, String)
captureProcess spec = do
  let wired = pipeOutput spec
  (_, mOut, mErr, ph) <- createProcess wired
  case (mOut, mErr) of
    (Just hout, Just herr) -> do
      mapM_ RW.prepareHandle [hout, herr]
      outDone <- drainConcurrently hout
      errDone <- drainConcurrently herr
      out <- takeDrained outDone
      err <- takeDrained errDone
      code <- waitForProcess ph
      pure (code, out, err)
    _ -> do
      code <- waitForProcess ph
      pure (code, "", "")

-- | 'captureProcess' that also reports each line as it arrives.
--
-- Capture alone makes a long child invisible: nothing is emitted until it
-- exits, so a build that is working and a build that is wedged look exactly
-- the same from outside. The output is still returned in full, so a caller
-- that reports failures with the captured text keeps doing so.
--
-- Both pipes are echoed through one lock, because two reader threads writing
-- a line each at the same time would interleave them mid-line.
captureProcessEchoing :: (String -> IO ()) -> CreateProcess -> IO (ExitCode, String, String)
captureProcessEchoing emit spec = do
  let wired = pipeOutput spec
  (_, mOut, mErr, ph) <- createProcess wired
  case (mOut, mErr) of
    (Just hout, Just herr) -> do
      mapM_ RW.prepareHandle [hout, herr]
      speaking <- newMVar ()
      let say line = withMVar speaking (\() -> emit line)
      outDone <- drainEchoing say hout
      errDone <- drainEchoing say herr
      out <- takeDrained outDone
      err <- takeDrained errDone
      code <- waitForProcess ph
      pure (code, out, err)
    _ -> do
      code <- waitForProcess ph
      pure (code, "", "")

-- | 'captureShellIn' that reports each line as it arrives.
captureShellInEchoing :: Maybe FilePath -> String -> (String -> IO ()) -> IO (ExitCode, String, String)
captureShellInEchoing mCwd command emit =
  captureProcessEchoing emit (pipeOutput (maybeInDirectory mCwd (shell command)))

-- | Drain a pipe line by line, echoing each line and keeping it.
drainEchoing :: (String -> IO ()) -> IO.Handle -> IO (MVar (Either Exception.SomeException String))
drainEchoing emit handle = do
  done <- newEmptyMVar
  _ <- forkIO (Exception.try (readLoop []) >>= putMVar done)
  pure done
  where
    readLoop accumulated = do
      ended <- IO.hIsEOF handle
      if ended
        then pure (unlines (reverse accumulated))
        else do
          line <- IO.hGetLine handle
          emit line
          readLoop (line : accumulated)

-- | Start draining a pipe now, reporting the result through an 'MVar'.
--
-- The exception is carried rather than thrown in the reader thread, where
-- nothing could catch it and the waiting 'takeMVar' would block forever.
drainConcurrently :: IO.Handle -> IO (MVar (Either Exception.SomeException String))
drainConcurrently handle = do
  done <- newEmptyMVar
  _ <- forkIO (Exception.try (RW.hGetContentsStrict handle) >>= putMVar done)
  pure done

-- | Wait for a drain, re-throwing whatever the reader thread caught.
takeDrained :: MVar (Either Exception.SomeException String) -> IO String
takeDrained done = takeMVar done >>= either Exception.throwIO pure
