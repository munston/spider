{-# LANGUAGE OverloadedStrings #-}

module ConnectorIdentity where

import Crypto.Error
import Crypto.Random
import qualified Crypto.PubKey.Ed25519 as Ed25519
import Data.Aeson
import qualified Data.ByteArray as BA
import Data.ByteArray.Encoding
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Char
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

data StoredIdentity = StoredIdentity String String

instance ToJSON StoredIdentity where
  toJSON (StoredIdentity interaction seed) =
    object ["schema" .= ("LLAMBDA_CONNECTOR_IDENTITY_V1" :: String), "interaction_id" .= interaction, "seed" .= seed]

instance FromJSON StoredIdentity where
  parseJSON = withObject "StoredIdentity" $ \o -> do
    schema <- o .: "schema"
    if schema /= ("LLAMBDA_CONNECTOR_IDENTITY_V1" :: String) then fail "unsupported connector identity" else pure ()
    StoredIdentity <$> o .: "interaction_id" <*> o .: "seed"

data Identity = Identity
  { identityInteraction :: String,
    identitySecret :: Ed25519.SecretKey,
    identityPublic :: Ed25519.PublicKey
  }

generateIdentity :: String -> IO (Either String Identity)
generateIdentity interaction
  | not (validInteraction interaction) = pure (Left "invalid interaction id")
  | otherwise = do
      seed <- getRandomBytes 32
      storeIdentity interaction seed

setIdentity :: String -> String -> IO (Either String Identity)
setIdentity interaction encoded
  | not (validInteraction interaction) = pure (Left "invalid interaction id")
  | otherwise =
      case decodeBase64Url encoded of
        Left problem -> pure (Left problem)
        Right seed
          | BS.length seed /= 32 -> pure (Left "connector seed must decode to 32 bytes")
          | otherwise -> storeIdentity interaction seed

storeIdentity :: String -> BS.ByteString -> IO (Either String Identity)
storeIdentity interaction seed =
  case makeIdentity interaction seed of
    Left problem -> pure (Left problem)
    Right identity -> do
      path <- identityPath interaction
      createDirectoryIfMissing True (takeDirectory path)
      RW.writeFileLazyBytes path (encode (StoredIdentity interaction (base64Url seed)))
      active <- activePath
      RW.writeFileTextAs active (interaction ++ "\n")
      pure (Right identity)

-- | Bind the connector to the interaction the browser is authorizing.
--
-- The site derives an account's interaction from its Firebase uid, so the
-- connector cannot know that id by itself. Choosing one locally is how a
-- connector ends up signing for an interaction that does not exist server-side:
-- the messages are then rejected as interaction-mismatch, and no share URL can
-- reach them because there is nothing on the server to share. The browser
-- already names the interaction when it registers an authorization, so that is
-- the moment to adopt it and the binding follows the account by itself.
--
-- An identity that already exists is kept and merely made active. Its public key
-- is registered against the interaction and every message signed under it was
-- verified with that key, so replacing it would invalidate the lot.
adoptInteraction :: String -> IO (Either String Identity)
adoptInteraction interaction
  | not (validInteraction interaction) = pure (Left "invalid interaction id")
  | otherwise = do
      path <- identityPath interaction
      present <- doesFileExist path
      if not present
        then generateIdentity interaction
        else do
          existing <- identityFor interaction
          case existing of
            Left problem -> pure (Left problem)
            Right identity -> do
              active <- activePath
              RW.writeFileTextAs active (interaction ++ "\n")
              pure (Right identity)

identityFor :: String -> IO (Either String Identity)
identityFor interaction = do
  path <- identityPath interaction
  present <- doesFileExist path
  if not present
    then pure (Left ("no connector identity configured for interaction " ++ interaction))
    else do
      decoded <- eitherDecodeFileStrict' path
      pure $ case decoded of
        Left problem -> Left problem
        Right (StoredIdentity stored seed)
          | stored /= interaction -> Left "connector identity interaction mismatch"
          | otherwise -> decodeBase64Url seed >>= makeIdentity interaction

activeIdentity :: IO (Either String Identity)
activeIdentity = do
  path <- activePath
  present <- doesFileExist path
  if not present
    then pure (Left "no active interaction identity; run interaction-key generate or set")
    else (trim <$> RW.readFileStrict path) >>= identityFor

publicKeyText :: Identity -> String
publicKeyText = base64Url . BA.convert . identityPublic

signIdentity :: Identity -> BS.ByteString -> String
signIdentity identity payload =
  base64Url (BA.convert (Ed25519.sign (identitySecret identity) (identityPublic identity) payload) :: BS.ByteString)

makeIdentity :: String -> BS.ByteString -> Either String Identity
-- LLAMBDA-DESIGN:CONN-IDENTITY-ED25519
makeIdentity interaction seed =
  case Ed25519.secretKey seed of
    CryptoFailed problem -> Left (show problem)
    CryptoPassed secret -> Right (Identity interaction secret (Ed25519.toPublic secret))

identityDirectory :: IO FilePath
identityDirectory = do
  root <- getXdgDirectory XdgConfig "llambda"
  pure (root </> "interaction-identities")

identityPath :: String -> IO FilePath
identityPath interaction = (</> interaction <.> "json") <$> identityDirectory

activePath :: IO FilePath
activePath = do
  dir <- identityDirectory
  createDirectoryIfMissing True dir
  pure (dir </> "active.txt")

base64Url :: BS.ByteString -> String
base64Url = B8.unpack . convertToBase Base64URLUnpadded

decodeBase64Url :: String -> Either String BS.ByteString
decodeBase64Url = convertFromBase Base64URLUnpadded . B8.pack

validInteraction :: String -> Bool
validInteraction value = not (null value) && length value <= 128 && all (\c -> isAlphaNum c || c `elem` ("-_" :: String)) value

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
