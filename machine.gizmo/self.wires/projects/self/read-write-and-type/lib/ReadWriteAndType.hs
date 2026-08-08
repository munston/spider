-- | Reading and writing text files without ever losing how they were encoded.
--
-- This is the foundation every text based operation in the collection reads and
-- writes through, sitting alongside @Folders@ and @Buttons@ at the base of the
-- self toolset. Ordinary 'readFile' on Windows applies native newline
-- translation and the locale encoding, and 'writeFile' re-encodes with whatever
-- the platform default happens to be. A file therefore cannot survive a
-- read/write round trip: a CRLF file edited by a patch comes back LF, and
-- nothing records that it changed. Normalising CRLF to LF on the way in without
-- a counterpart on the way out discards the original form at the first read.
--
-- This module makes the file's form part of its type. 'readFileText' returns the
-- body already normalised to LF -- which is what every consumer wants to match,
-- split and patch against -- carried together with the newline style it arrived
-- in. 'writeFileText' puts that style back. Round tripping a file through read
-- and write is byte-identical, so line endings stop being something a caller has
-- to think about, or can silently get wrong.
--
-- System.IO exports its own Newline type, which is about how a Handle
-- translates. Ours is a property of a file that has been read, so System.IO is
-- taken qualified here: shielding an import to hide the clash is not allowed in
-- this codebase, and qualifying says which one is meant at every use.
module ReadWriteAndType where

import qualified Control.Exception as Exception
import qualified System.IO as IO
import System.FilePath

-- | The line ending a file uses on disk.
data Newline
  = -- | @\\n@, the form every Unix tool and every Haskell source file uses.
    Lf
  | -- | @\\r\\n@, the form Windows batch and PowerShell scripts require.
    CrLf
  deriving (Eq, Show)

-- | A file's text together with the form it is stored in.
--
-- @fileTextBody@ is always LF normalised, so consumers can match on @"\\n"@
-- without caring where the file came from. @fileTextNewline@ is what
-- 'writeFileText' will restore.
data FileText = FileText
  { fileTextPath :: FilePath,
    fileTextNewline :: Newline,
    fileTextBody :: String
  }
  deriving (Eq, Show)

-- | Read a file preserving its bytes exactly, then report it LF normalised.
--
-- The handle takes UTF-8//ROUNDTRIP so bytes that are not valid UTF-8 survive
-- unchanged rather than throwing, and 'IO.noNewlineTranslation' so the platform
-- does not silently rewrite line endings before we can observe them. This is the
-- same pairing operations-hs already uses for its own streams.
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

-- | Write a file that has no previous form to preserve, choosing the newline
-- style from the path. Use this only for files being created; for anything that
-- already exists, read it first so its actual form is what gets restored.
writeFileTextAs :: FilePath -> String -> IO ()
writeFileTextAs path body =
  writeRaw path (applyNewline (newlineForPath path) (normalizeToLf body))

-- | The on-disk bytes this text corresponds to.
renderFileText :: FileText -> String
renderFileText ft = applyNewline (fileTextNewline ft) (fileTextBody ft)

-- | Which newline style a file uses.
--
-- A file is CRLF when it contains a CRLF and no bare LF; anything else, including
-- a file with no line break at all, is treated as LF. Mixed files therefore
-- normalise to LF rather than being preserved in their mixed state, which is
-- deliberate: mixed endings are the defect this module exists to stop.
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

-- | The newline style to give a newly created file.
--
-- Windows script hosts require CRLF; everything else in this collection is LF.
-- Encoding the rule here means no caller has to decide it, and no agent editing
-- this tree has to know it.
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

-- | Expand LF to the requested form. Input must already be LF normalised.
applyNewline :: Newline -> String -> String
applyNewline Lf = id
applyNewline CrLf = concatMap expand
  where
    expand '\n' = "\r\n"
    expand c = [c]

readRaw :: FilePath -> IO String
readRaw path =
  IO.withFile path IO.ReadMode $ \handle -> do
    prepare handle
    body <- IO.hGetContents handle
    _ <- Exception.evaluate (length body)
    pure body

writeRaw :: FilePath -> String -> IO ()
writeRaw path body =
  IO.withFile path IO.WriteMode $ \handle -> do
    prepare handle
    IO.hPutStr handle body

prepare :: IO.Handle -> IO ()
prepare handle = do
  encoding <- IO.mkTextEncoding "UTF-8//ROUNDTRIP"
  IO.hSetEncoding handle encoding
  IO.hSetNewlineMode handle IO.noNewlineTranslation
