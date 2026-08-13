-- | Versions held in config files, so that publication has one place to write
-- and every printout has one place to read.
--
-- A version is currently restated wherever it is needed. The connector declares
-- 0.2.0.0 in its .cabal, reports "0.2.0" from its health route and "0.1.0" from
-- its MCP server info, and those three drifted apart because nothing made them
-- agree. Publication then has to find every restatement to bump a version,
-- which is the kind of search that silently misses one.
--
-- The fix is a file rather than a constant: publication writes the config, and
-- anything that states a version reads it. The format is the same @name: value@
-- shape the descriptors already use, so it is readable and diffable, and it is
-- deliberately not tied to any product.
module ReadWriteAndType.Version where

import Data.Char
import Data.List
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.Transaction as Transaction

-- | A four-part version. Cabal wants all four, most printouts want three, and
-- keeping the fourth rather than discarding it means a build bump survives a
-- read/write round trip instead of being silently dropped.
data Version = Version
  { versionMajor :: Int,
    versionMinor :: Int,
    versionPatch :: Int,
    versionBuild :: Int
  }
  deriving (Eq, Ord, Show)

zeroVersion :: Version
zeroVersion = Version 0 0 0 0

-- | Parse a dotted version. One to four parts are accepted, missing parts being
-- zero, because the same version is written "0.2", "0.2.0" and "0.2.0.0" in
-- different files and all three mean the same release.
parseVersion :: String -> Either String Version
parseVersion text =
  case traverse part (splitOn '.' (trim text)) of
    Left err -> Left err
    Right parts
      | null parts || length parts > 4 -> Left ("not a version: " ++ text)
      | otherwise -> case take 4 (parts ++ repeat 0) of
          [a, b, c, d] -> Right (Version a b c d)
          _ -> Left ("not a version: " ++ text)
  where
    part chunk
      | not (null chunk) && all isDigit chunk = Right (read chunk)
      | otherwise = Left ("not a version: " ++ text)

-- | Three parts, which is what a human-facing printout should say.
renderVersion :: Version -> String
renderVersion v = intercalate "." (map show [versionMajor v, versionMinor v, versionPatch v])

-- | Four parts, which is what a .cabal version field must say.
renderVersionFull :: Version -> String
renderVersionFull v =
  intercalate "." (map show [versionMajor v, versionMinor v, versionPatch v, versionBuild v])

bumpMajor :: Version -> Version
bumpMajor v = Version (versionMajor v + 1) 0 0 0

bumpMinor :: Version -> Version
bumpMinor v = Version (versionMajor v) (versionMinor v + 1) 0 0

bumpPatch :: Version -> Version
bumpPatch v = Version (versionMajor v) (versionMinor v) (versionPatch v + 1) 0

bumpBuild :: Version -> Version
bumpBuild v = v {versionBuild = versionBuild v + 1}

-- | The conventional file name for a collection's versions.
--
-- Named once here so that publication, shipping and site deployment cannot
-- disagree about which file they are updating. Each of those runs from a
-- different layer and none of them may hardcode its own answer.
versionConfigName :: FilePath
versionConfigName = "versions.config"

-- | Where a collection keeps its versions: at its root, beside the installers,
-- so it travels with the collection and one file answers for the whole thing.
versionConfigPath :: FilePath -> FilePath
versionConfigPath root = root </> versionConfigName

-- | A version config: named versions in declaration order.
--
-- Order is preserved rather than sorted so that rewriting a config produces a
-- diff of the one line that changed, not a reordering of the whole file.
type VersionConfig = [(String, Version)]

-- | Parse a config. Blank lines and @#@ comments are ignored; every other line
-- must be @name: version@, because a line that was meant to be a version and
-- cannot be read as one is a mistake worth reporting rather than skipping.
parseVersionConfig :: String -> Either String VersionConfig
parseVersionConfig text = do
  entries <- traverse entry (filter meaningful (map trim (lines text)))
  let names = map fst entries
      duplicates = nub [name | name <- names, length (filter (== name) names) > 1]
  if null duplicates
    then Right entries
    else Left ("duplicate version entries: " ++ intercalate ", " duplicates)
  where
    meaningful line = not (null line) && not ("#" `isPrefixOf` line)
    entry line =
      case break (== ':') line of
        (name, ':' : value)
          | not (null (trim name)) ->
              case parseVersion value of
                Left err -> Left (err ++ " (in " ++ trim name ++ ")")
                Right v -> Right (trim name, v)
        _ -> Left ("not a version entry: " ++ line)

renderVersionConfig :: VersionConfig -> String
renderVersionConfig entries =
  unlines [name ++ ": " ++ renderVersionFull v | (name, v) <- entries]

-- | Read a config, treating a missing file as empty so a first publication does
-- not have to create one by hand.
readVersionConfig :: FilePath -> IO VersionConfig
readVersionConfig path = do
  exists <- doesFileExist path
  if not exists
    then pure []
    else do
      text <- RW.readFileStrict path
      either fail pure (parseVersionConfig text)

writeVersionConfig :: FilePath -> VersionConfig -> IO ()
writeVersionConfig path = RW.writeFileTextAs path . renderVersionConfig

lookupVersion :: String -> VersionConfig -> Maybe Version
lookupVersion = lookup

-- | Set a version, keeping the entry in place when it exists and appending it
-- when it does not.
setVersion :: String -> Version -> VersionConfig -> VersionConfig
setVersion name v entries
  | any ((== name) . fst) entries = [(n, if n == name then v else old) | (n, old) <- entries]
  | otherwise = entries ++ [(name, v)]

-- | The version a printout should state, or "0.0.0" when the config does not
-- name it. A printout must not fail because a version is missing; publication
-- is where a missing entry is an error.
statedVersion :: String -> VersionConfig -> String
statedVersion name = maybe (renderVersion zeroVersion) renderVersion . lookupVersion name

-- | Raise a named version by one patch step and write the file back.
--
-- The whole point of the config is that a release bump is one call from
-- whichever layer is releasing, rather than a search for every restatement.
-- A name that is not yet present starts at 0.0.1, so adding a component to a
-- collection needs no preparatory edit.
bumpVersionIn :: FilePath -> String -> IO Version
bumpVersionIn path name = do
  entries <- readVersionConfig path
  let next = maybe (Version 0 0 1 0) bumpPatch (lookupVersion name entries)
  writeVersionConfig path (setVersion name next entries)
  pure next

-- | Read one stated version straight from a collection, for a caller that only
-- wants to print it and has no interest in the rest of the file.
collectionVersion :: FilePath -> String -> IO String
collectionVersion root name = statedVersion name <$> readVersionConfig (versionConfigPath root)

-- | Replace the package-level Cabal version while leaving component fields and
-- formatting alone. A missing or repeated package version is an error because
-- publication must never claim a release whose executable was not rebuilt
-- from that same version.
rewriteCabalVersion :: Version -> String -> Either String String
rewriteCabalVersion version source =
  case [index | (index, line) <- zip [0 :: Int ..] sourceLines, "version:" `isPrefixOf` line] of
    [target] -> Right (unlines (replaceAt target ("version: " ++ renderVersionFull version) sourceLines))
    [] -> Left "package-level Cabal version field not found"
    _ -> Left "multiple package-level Cabal version fields found"
  where
    sourceLines = lines source
    replaceAt target replacement values =
      [if index == target then replacement else value | (index, value) <- zip [0 :: Int ..] values]

-- | Reserve the next release and stamp its Cabal package in one validated
-- operation. Both input files are read and the Cabal rewrite is proven before
-- either output is written.
bumpAndStampCabal :: FilePath -> String -> FilePath -> IO Version
bumpAndStampCabal configPath name cabalPath = do
  entries <- readVersionConfig configPath
  cabalText <- RW.readFileStrict cabalPath
  let next = maybe (Version 0 0 1 0) bumpPatch (lookupVersion name entries)
  rewritten <- either fail pure (rewriteCabalVersion next cabalText)
  Transaction.replaceTextFiles
    [ (configPath, renderVersionConfig (setVersion name next entries)),
      (cabalPath, rewritten)
    ]
  pure next

splitOn :: Char -> String -> [String]
splitOn sep text =
  case break (== sep) text of
    (chunk, []) -> [chunk]
    (chunk, _ : rest) -> chunk : splitOn sep rest

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse
