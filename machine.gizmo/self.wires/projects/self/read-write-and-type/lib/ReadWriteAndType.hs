-- | Sole text foundation for the collection: Read, Write, and Type.
--
-- * Read / Write — every file and pipe text path (encoding, newlines, bytes).
-- * Type — operator UI: putStr, putStrLn, getLine, print, and related
--   human-facing interaction. There is no ambient Prelude text I/O.
-- * Process control — 'ReadWriteAndType.CommandProcessor' (submodule). There
--   is no ambient 'System.Process'; child processes and shell runs go there.
--
-- Call sites import this module (typically @qualified as RW@). They must not
-- open text handles, set encodings, normalise line endings, talk to the
-- operator via Prelude, or invent local wrappers of their own.
--
-- System.IO's own Newline type is about Handle translation. Ours is a property
-- of a file that has been read, so System.IO is taken qualified: shielding an
-- import to hide the clash is not allowed in this codebase.
module ReadWriteAndType where

import Control.Monad
import qualified Control.Exception as Exception
import Data.Char
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified System.Directory as Directory
import qualified System.IO as IO
-- System.IO exports the TextEncoding type but not its name accessor, which is
-- what lets prepareHandle compare the handle's current encoding against the one
-- it would set. Without the comparison it must set unconditionally, and setting
-- is what flushes the read buffer and breaks console input.
import qualified GHC.IO.Encoding as Encoding
import Data.IORef
import qualified System.IO.Unsafe as Unsafe
import System.FilePath

-- ---------------------------------------------------------------------------
-- File form
-- ---------------------------------------------------------------------------

-- | The line ending a file uses on disk.
data Newline
  = -- | @\\n@, the form every Unix tool and every Haskell source file uses.
    Lf
  | -- | @\\r\\n@, the form Windows batch and PowerShell scripts require.
    CrLf
  deriving (Eq, Show)

-- | A file's text together with the form it is stored in.
--
-- @fileTextBody@ is always LF normalised, so consumers can match on @"\\n"@.
-- @fileTextNewline@ is what 'writeFileText' will restore.
data FileText = FileText
  { fileTextPath :: FilePath,
    fileTextNewline :: Newline,
    fileTextBody :: String
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- File read / write (UTF-8//ROUNDTRIP, no platform newline rewrite)
-- ---------------------------------------------------------------------------

-- | Read a file preserving its bytes exactly, then report it LF normalised.
readFileText :: FilePath -> IO FileText
readFileText path = do
  raw <- readRaw path
  pure
    FileText
      { fileTextPath = path,
        fileTextNewline = detectNewline raw,
        fileTextBody = normalizeToLf raw
      }

-- | Write text back in the form it was read in.
writeFileText :: FileText -> IO ()
writeFileText ft = writeRaw (fileTextPath ft) (renderFileText ft)

-- | Write a newly created file, choosing newline style from the path.
writeFileTextAs :: FilePath -> String -> IO ()
writeFileTextAs path body =
  writeRaw path (applyNewline (newlineForPath path) (normalizeToLf body))

-- | Strict read of the LF-normalised body alone. Forces the handle closed.
readFileStrict :: FilePath -> IO String
readFileStrict path = do
  body <- fileTextBody <$> readFileText path
  _ <- Exception.evaluate (length body)
  pure body

-- | Atomic replace: write to @path.tmp@ then rename into place.
writeFileReplace :: FilePath -> String -> IO ()
writeFileReplace path content = do
  let tmp = path ++ ".tmp"
  writeFileTextAs tmp content
  exists <- Directory.doesFileExist path
  when exists (Directory.removeFile path)
  Directory.renameFile tmp path

-- | First line of a text file (stamp markers, single-line fingerprints).
readFileFirstLine :: FilePath -> IO String
readFileFirstLine path = do
  body <- readFileStrict path
  pure (takeWhile (/= '\n') body)

-- | Read a file as latin1: each byte becomes one Char. Used for content
-- fingerprints over mixed binary/text artefacts where UTF-8 would reject
-- bytes. Not a substitute for 'readFileStrict' on source text.
readFileLatin1 :: FilePath -> IO String
readFileLatin1 path =
  IO.withFile path IO.ReadMode $ \handle -> do
    IO.hSetEncoding handle IO.latin1
    IO.hSetNewlineMode handle IO.noNewlineTranslation
    body <- IO.hGetContents handle
    _ <- Exception.evaluate (length body)
    pure body

-- | Write raw bytes (already-encoded UTF-8 JSON, patch payloads, etc.).
writeFileBytes :: FilePath -> BS.ByteString -> IO ()
writeFileBytes path bytes =
  IO.withFile path IO.WriteMode $ \handle -> do
    IO.hSetBinaryMode handle True
    BS.hPut handle bytes

-- | Lazy-bytestring variant of 'writeFileBytes'.
writeFileLazyBytes :: FilePath -> LBS.ByteString -> IO ()
writeFileLazyBytes path bytes =
  IO.withFile path IO.WriteMode $ \handle -> do
    IO.hSetBinaryMode handle True
    LBS.hPut handle bytes

-- | Read raw file bytes without decoding as characters.
readFileBytes :: FilePath -> IO BS.ByteString
readFileBytes path =
  IO.withFile path IO.ReadMode $ \handle -> do
    IO.hSetBinaryMode handle True
    BS.hGetContents handle

-- | Lazy-bytestring read of raw file bytes.
readFileLazyBytes :: FilePath -> IO LBS.ByteString
readFileLazyBytes path =
  IO.withFile path IO.ReadMode $ \handle -> do
    IO.hSetBinaryMode handle True
    LBS.hGetContents handle

-- | On-disk bytes corresponding to a 'FileText'.
renderFileText :: FileText -> String
renderFileText ft = applyNewline (fileTextNewline ft) (fileTextBody ft)

-- ---------------------------------------------------------------------------
-- Handle policy (process pipes, temp handles)
-- ---------------------------------------------------------------------------

-- | Express a path relative to a directory, stepping up with @..@ when needed.
--
-- System.FilePath.makeRelative returns the target unchanged when it does not
-- sit beneath the base, and never emits a parent step. Generated files in this
-- collection routinely reference siblings, so makeRelative silently hands
-- back an absolute path and pins the generated file to the writing machine.
-- Different drives have no relative expression; returning the target lets the
-- caller reject that case with 'isAbsolute'.
relativePathFrom :: FilePath -> FilePath -> FilePath
relativePathFrom base target =
  case dropCommonPrefix (splitDirectories (normalise base)) (splitDirectories (normalise target)) of
    Nothing -> target
    Just ([], []) -> "."
    Just (baseRest, targetRest) -> joinPath (replicate (length baseRest) ".." ++ targetRest)

dropCommonPrefix :: [FilePath] -> [FilePath] -> Maybe ([FilePath], [FilePath])
dropCommonPrefix [] ys = Just ([], ys)
dropCommonPrefix xs [] = Just (xs, [])
dropCommonPrefix xs@(x : xt) ys@(y : yt)
  | map toLower x == map toLower y = dropCommonPrefix xt yt
  | isDriveSegment x || isDriveSegment y = Nothing
  | otherwise = Just (xs, ys)

isDriveSegment :: FilePath -> Bool
isDriveSegment (_ : ':' : _) = True
isDriveSegment _ = False

-- | UTF-8//ROUNDTRIP encoding used for every text handle in the collection.
utf8RoundtripEncoding :: IO IO.TextEncoding
utf8RoundtripEncoding = IO.mkTextEncoding "UTF-8//ROUNDTRIP"

-- | Prepare a handle for textual use: UTF-8//ROUNDTRIP, no newline translation.
--
-- Inspect before setting. Reapplying 'hSetNewlineMode' flushes a read buffer.
-- On a non-seekable console pipe that flush attempts to seek backwards after
-- the first character and throws. This made every character after the first in
-- the connector REPL capable of terminating `await` or `discover` input.
prepareHandle :: IO.Handle -> IO ()
prepareHandle handle = do
  done <- readIORef preparedHandles
  unless (handle `elem` done) $ do
    encoding <- utf8RoundtripEncoding
    currentEncoding <- IO.hGetEncoding handle
    unless (fmap Encoding.textEncodingName currentEncoding == Just (Encoding.textEncodingName encoding)) $
      IO.hSetEncoding handle encoding
    IO.hSetNewlineMode handle IO.noNewlineTranslation
    modifyIORef' preparedHandles (handle :)

-- | Handles already prepared in this process.
--
-- There is no getter for a handle's newline mode -- System.IO exposes
-- hSetNewlineMode and no counterpart -- so "has this already been set" cannot
-- be answered by asking the handle. Remembering which handles we prepared
-- answers it directly, and preparation is idempotent by construction rather
-- than by inspection. A handful of handles live in a process, so a list is the
-- right size of structure, and Handle's Eq is identity.
{-# NOINLINE preparedHandles #-}
preparedHandles :: IORef [IO.Handle]
preparedHandles = Unsafe.unsafePerformIO (newIORef [])

-- | Strict 'hGetContents' after 'prepareHandle' (forces full drain).
hGetContentsStrict :: IO.Handle -> IO String
hGetContentsStrict handle = do
  prepareHandle handle
  body <- IO.hGetContents handle
  _ <- Exception.evaluate (length body)
  pure body

-- | Write a String to a handle under collection text policy.
hPutStrText :: IO.Handle -> String -> IO ()
hPutStrText handle body = do
  prepareHandle handle
  IO.hPutStr handle body

-- | Write a line (with trailing newline) under collection text policy.
hPutStrLnText :: IO.Handle -> String -> IO ()
hPutStrLnText handle body = hPutStrText handle (body ++ "\n")

-- ---------------------------------------------------------------------------
-- Operator UI (the Type half — human-facing text I/O)
--
-- These names intentionally mirror Prelude so call sites use RW.putStrLn.
-- Bodies call handle primitives, not Prelude, so there is no need to hide
-- Prelude imports (which is forbidden).
-- ---------------------------------------------------------------------------

-- | Write to stdout without a trailing newline.
putStr :: String -> IO ()
putStr = hPutStrText IO.stdout

-- | Write a line to stdout.
putStrLn :: String -> IO ()
putStrLn = hPutStrLnText IO.stdout

-- | Write to stderr without a trailing newline.
putStrErr :: String -> IO ()
putStrErr = hPutStrText IO.stderr

-- | Write a line to stderr.
putStrLnErr :: String -> IO ()
putStrLnErr = hPutStrLnText IO.stderr

-- | Read one line from stdin (UTF-8//ROUNDTRIP, no newline translation).
getLine :: IO String
getLine = do
  prepareHandle IO.stdin
  IO.hGetLine IO.stdin

-- | Lazy stdin drain under collection text policy.
getContents :: IO String
getContents = do
  prepareHandle IO.stdin
  IO.hGetContents IO.stdin

-- | Force full stdin drain and close the lazy handle.
getContentsStrict :: IO String
getContentsStrict = hGetContentsStrict IO.stdin

-- | Show a value to the operator on stdout (one line).
print :: (Show a) => a -> IO ()
print value = hPutStrLnText IO.stdout (show value)

-- | Write one character to stdout.
putChar :: Char -> IO ()
putChar c = hPutStrText IO.stdout [c]

-- | Read one character from stdin.
getChar :: IO Char
getChar = do
  prepareHandle IO.stdin
  IO.hGetChar IO.stdin

-- | Read a Show-encoded value from stdin (one line).
readLn :: (Read a) => IO a
readLn = do
  prepareHandle IO.stdin
  line <- IO.hGetLine IO.stdin
  case reads line of
    [(value, rest)] | all isSpace rest -> pure value
    _ -> fail ("readLn: no parse: " ++ show line)

-- | Flush a text handle after preparing it.
hFlush :: IO.Handle -> IO ()
hFlush handle = do
  prepareHandle handle
  IO.hFlush handle

-- | Flush stdout.
hFlushStdout :: IO ()
hFlushStdout = hFlush IO.stdout

-- | Flush stderr.
hFlushStderr :: IO ()
hFlushStderr = hFlush IO.stderr

-- | Whether stdin is at EOF.
isEOF :: IO Bool
isEOF = do
  prepareHandle IO.stdin
  IO.hIsEOF IO.stdin

-- | Whether a handle is at EOF under collection text policy.
hIsEOF :: IO.Handle -> IO Bool
hIsEOF handle = do
  prepareHandle handle
  IO.hIsEOF handle

-- | Read one line from a handle under collection text policy.
hGetLineText :: IO.Handle -> IO String
hGetLineText handle = do
  prepareHandle handle
  IO.hGetLine handle

-- | Standard handles (use only with the helpers in this module).
stdin :: IO.Handle
stdin = IO.stdin

stdout :: IO.Handle
stdout = IO.stdout

stderr :: IO.Handle
stderr = IO.stderr

-- | Buffering modes for operator streams.
data BufferMode
  = NoBuffering
  | LineBuffering
  | BlockBuffering (Maybe Int)
  deriving (Eq, Show)

-- | Set buffering on a handle.
hSetBuffering :: IO.Handle -> BufferMode -> IO ()
hSetBuffering handle mode = IO.hSetBuffering handle (toIoBuffer mode)

-- | Current buffering mode of a handle.
hGetBuffering :: IO.Handle -> IO BufferMode
hGetBuffering handle = fromIoBuffer <$> IO.hGetBuffering handle

toIoBuffer :: BufferMode -> IO.BufferMode
toIoBuffer NoBuffering = IO.NoBuffering
toIoBuffer LineBuffering = IO.LineBuffering
toIoBuffer (BlockBuffering n) = IO.BlockBuffering n

fromIoBuffer :: IO.BufferMode -> BufferMode
fromIoBuffer IO.NoBuffering = NoBuffering
fromIoBuffer IO.LineBuffering = LineBuffering
fromIoBuffer (IO.BlockBuffering n) = BlockBuffering n

-- | Open a path for raw binary write (process stdout capture, not text decode).
openBinaryWriteHandle :: FilePath -> IO IO.Handle
openBinaryWriteHandle path = IO.openBinaryFile path IO.WriteMode

-- | Close a handle opened through this module's helpers.
hClose :: IO.Handle -> IO ()
hClose = IO.hClose

-- | Create an empty temp file path (handle closed) for a subsequent write
-- through this module.
withTempFilePath :: String -> (FilePath -> IO a) -> IO a
withTempFilePath template action = do
  dir <- Directory.getTemporaryDirectory
  (path, handle) <- IO.openTempFile dir template
  IO.hClose handle
  action path `Exception.finally` ignoreMissing path
  where
    ignoreMissing p = do
      _ <- Exception.try (Directory.removeFile p) :: IO (Either Exception.SomeException ())
      pure ()

-- | Allocate a unique empty directory via the temp-file name generator.
withTempDirectory :: String -> (FilePath -> IO a) -> IO a
withTempDirectory template action = do
  parent <- Directory.getTemporaryDirectory
  (path, handle) <- IO.openTempFile parent template
  IO.hClose handle
  Directory.removeFile path
  Directory.createDirectory path
  action path `Exception.finally` Directory.removeDirectoryRecursive path

-- ---------------------------------------------------------------------------
-- Newline / form helpers
-- ---------------------------------------------------------------------------

detectNewline :: String -> Newline
detectNewline text
  | crlfCount > 0 && bareLfCount == 0 = CrLf
  | otherwise = Lf
  where
    (crlfCount, bareLfCount) = countEndings text

countEndings :: String -> (Int, Int)
countEndings = go 0 0
  where
    go crlf lf [] = (crlf, lf)
    go crlf lf ('\r' : '\n' : rest) = go (crlf + 1) lf rest
    go crlf lf ('\n' : rest) = go crlf (lf + 1) rest
    go crlf lf (_ : rest) = go crlf lf rest

newlineForPath :: FilePath -> Newline
newlineForPath path
  | takeExtension path `elem` crlfExtensions = CrLf
  | otherwise = Lf
  where
    crlfExtensions = [".bat", ".cmd", ".ps1"]

-- | Collapse CRLF and bare CR to LF.
normalizeToLf :: String -> String
normalizeToLf [] = []
normalizeToLf ('\r' : '\n' : rest) = '\n' : normalizeToLf rest
normalizeToLf ('\r' : rest) = '\n' : normalizeToLf rest
normalizeToLf (c : rest) = c : normalizeToLf rest

-- | Alias retained for callers that used the older HsText name.
normalizeLineEndings :: String -> String
normalizeLineEndings = normalizeToLf

-- | Expand LF to the requested form. Input must already be LF normalised.
applyNewline :: Newline -> String -> String
applyNewline Lf = id
applyNewline CrLf = concatMap expand
  where
    expand '\n' = "\r\n"
    expand c = [c]

-- ---------------------------------------------------------------------------
-- Shared string-form helpers
-- ---------------------------------------------------------------------------

trimBlock :: String -> String
trimBlock = reverse . dropWhile isSpace . reverse . dropWhile isSpace

trimLine :: String -> String
trimLine = dropWhile isSpace

-- | Trim trailing newline/space/tab (stamp and shell-output lines).
trimTrailing :: String -> String
trimTrailing = reverse . dropWhile (`elem` ['\n', '\r', ' ', '\t']) . reverse

prefixOf :: String -> String -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (x : xs) (y : ys) = x == y && prefixOf xs ys

joinWith :: String -> [String] -> String
joinWith _ [] = ""
joinWith _ [x] = x
joinWith sep (x : xs) = x ++ sep ++ joinWith sep xs

isTopLevelLine :: String -> Bool
isTopLevelLine line =
  case line of
    [] -> False
    ' ' : _ -> False
    '\t' : _ -> False
    _ -> True

isSkippableTopLine :: String -> Bool
isSkippableTopLine line =
  let t = trimLine line
   in null t || "--" `prefixOf` t || "{-" `prefixOf` t || "{-#" `prefixOf` t

lineCount :: String -> Int
lineCount text = length (lines text)

-- ---------------------------------------------------------------------------
-- Internal raw path I/O (only this module opens text files)
-- ---------------------------------------------------------------------------

readRaw :: FilePath -> IO String
readRaw path =
  IO.withFile path IO.ReadMode $ \handle -> do
    prepareHandle handle
    body <- IO.hGetContents handle
    _ <- Exception.evaluate (length body)
    pure body

writeRaw :: FilePath -> String -> IO ()
writeRaw path body =
  IO.withFile path IO.WriteMode $ \handle -> do
    prepareHandle handle
    IO.hPutStr handle body
