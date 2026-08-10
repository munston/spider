{-# LANGUAGE OverloadedStrings #-}

-- | The allowlist that turns a symbolic collection id into a real path.
--
-- A downloaded envelope names a collection symbolically. It never carries a
-- path, and nothing here will invent one: resolution only ever succeeds for an
-- id the machine's owner has already registered locally, and the registration
-- is a local act at the console. That is the whole trust boundary — a patch can
-- ask for @work@, it cannot ask for @C:\\somewhere-else@, and if @work@ was
-- never registered the answer is no.
--
-- The resolved root is then handed to micron as --collection-root. Micron
-- validates it again on its own account, because a root that stopped being a
-- collection since it was registered should fail at the point of use.
module Collections where

import Data.Aeson
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Char
import Data.List
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

data Collection = Collection
  { collectionId :: String,
    collectionRoot :: FilePath
  }

instance ToJSON Collection where
  toJSON c = object ["id" .= collectionId c, "root" .= collectionRoot c]

instance FromJSON Collection where
  parseJSON = withObject "Collection" $ \o ->
    Collection <$> o .: "id" <*> o .: "root"

collectionsPath :: IO FilePath
collectionsPath = do
  dir <- getXdgDirectory XdgConfig "llambda"
  pure (dir </> "collections.jsonl")

-- | A symbolic id is a short local label, not a path.
--
-- Rejecting separators and dots here is what stops an id from being smuggled
-- through as a relative path once it reaches the filesystem.
validId :: String -> Bool
-- LLAMBDA-DESIGN:CONN-COLLECTION-SYMBOL
validId value =
  not (null value)
    && length value <= 64
    && all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-_" :: String)) value

-- | Register a collection under a symbolic id.
--
-- The path is canonicalised and checked to be a collection at registration, so
-- a typo is refused at the console where someone can see it rather than at
-- landing time. Re-registering an id replaces it.
registerCollection :: String -> FilePath -> IO (Either String Collection)
registerCollection theId path
  | not (validId theId) =
      pure (Left ("not a valid collection id: " ++ theId ++ " (letters, digits, dash, underscore)"))
  | otherwise = do
      absolute <- canonicalizePath path
      present <- doesDirectoryExist (absolute </> "machine.gizmo")
      if not present
        then pure (Left ("not a gizmos collection: " ++ absolute))
        else do
          existing <- readCollections
          let entry = Collection theId absolute
              kept = [c | c <- existing, collectionId c /= theId]
          writeCollections (kept ++ [entry])
          pure (Right entry)

forgetCollection :: String -> IO Bool
forgetCollection theId = do
  existing <- readCollections
  let kept = [c | c <- existing, collectionId c /= theId]
  if length kept == length existing
    then pure False
    else writeCollections kept >> pure True

-- | Resolve a symbolic id to a canonical root, or refuse.
resolveCollection :: String -> IO (Either String FilePath)
resolveCollection theId
  | not (validId theId) = pure (Left ("not a valid collection id: " ++ theId))
  | otherwise = do
      existing <- readCollections
      case [collectionRoot c | c <- existing, collectionId c == theId] of
        (root : _) -> pure (Right root)
        [] -> pure (Left ("no collection registered as: " ++ theId))

readCollections :: IO [Collection]
readCollections = do
  path <- collectionsPath
  present <- doesFileExist path
  if not present
    then pure []
    else do
      text <- RW.readFileStrict path
      length text `seq` pure ()
      pure [c | line <- lines text, Just c <- [decodeLine line]]

decodeLine :: String -> Maybe Collection
decodeLine line
  | all isSpace line = Nothing
  | otherwise = decode (BL.pack line)

writeCollections :: [Collection] -> IO ()
writeCollections entries = do
  path <- collectionsPath
  createDirectoryIfMissing True (takeDirectory path)
  RW.writeFileTextAs path (unlines [BL.unpack (encode c) | c <- entries])

renderCollections :: [Collection] -> String
renderCollections [] = "No collections registered.\n"
renderCollections entries =
  unlines [collectionId c ++ "  " ++ collectionRoot c | c <- sortOn collectionId entries]
