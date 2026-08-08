{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Char
import Data.List
import Data.Maybe
import Network.Socket
import Network.Socket.ByteString
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import System.Process

port :: ServiceName
port = "48731"

data ChatRequest = ChatRequest { message :: String }

instance FromJSON ChatRequest where
  parseJSON = withObject "ChatRequest" $ \o -> ChatRequest <$> o .: "message"

data ChatResponse = ChatResponse
  { ok :: Bool
  , reply :: String
  , status :: String
  }

instance ToJSON ChatResponse where
  toJSON r = object ["ok" .= ok r, "reply" .= reply r, "status" .= status r]

main :: IO ()
main = getArgs >>= dispatch

dispatch :: [String] -> IO ()
dispatch [] = serve
dispatch ["serve"] = serve
dispatch ["health"] = healthValue >>= BL.putStr . encode
dispatch ["configure", key] = configure key
dispatch _ = fail "usage: llambda-local-connector [serve|health|configure API_KEY]"

configure :: String -> IO ()
configure key = do
  dir <- configDirectory
  createDirectoryIfMissing True dir
  writeFile (dir </> "nvidia-api-key.local.txt") (key ++ "\n")
  putStrLn "NVIDIA API key configured for llambda local connector"

serve :: IO ()
serve = withSocketsDo $ do
  addr <- resolve
  bracketSocket addr $ \sock -> do
    putStrLn "llambda local connector listening on http://127.0.0.1:48731"
    forever $ do
      (conn, _) <- accept sock
      void $ forkFinally (handleConnection conn) (const (close conn))

resolve :: IO AddrInfo
resolve = do
  let hints = defaultHints { addrFlags = [AI_PASSIVE], addrSocketType = Stream, addrFamily = AF_INET }
  head <$> getAddrInfo (Just hints) (Just "127.0.0.1") (Just port)

bracketSocket :: AddrInfo -> (Socket -> IO a) -> IO a
bracketSocket addr action = do
  sock <- socket (addrFamily addr) (addrSocketType addr) (addrProtocol addr)
  setSocketOption sock ReuseAddr 1
  bind sock (addrAddress addr)
  listen sock 16
  result <- action sock
  close sock
  pure result

handleConnection :: Socket -> IO ()
handleConnection conn = do
  request <- receiveRequest conn
  case request of
    Nothing -> sendJson conn 400 Nothing (object ["ok" .= False, "error" .= ("invalid request" :: String)])
    Just (method, path, headers, body) -> route conn method path headers body

route :: Socket -> B8.ByteString -> B8.ByteString -> [(B8.ByteString, B8.ByteString)] -> BS.ByteString -> IO ()
route conn "OPTIONS" _ headers _ = sendEmpty conn 204 (allowedOrigin headers)
route conn "GET" "/health" headers _ = healthValue >>= sendJson conn 200 (allowedOrigin headers)
route conn "POST" "/chat" headers body = do
  result <- case decodeStrict' body of
    Nothing -> pure (ChatResponse False "Invalid chat request." "Request failed")
    Just request -> runChat request
  sendJson conn (if ok result then 200 else 500) (allowedOrigin headers) result
route conn _ _ headers _ = sendJson conn 404 (allowedOrigin headers) (object ["ok" .= False, "error" .= ("not found" :: String)])

healthValue :: IO Value
healthValue = do
  configured <- providerConfigured
  pure $ object
    [ "ok" .= True
    , "runtime" .= ("llambda-local-connector" :: String)
    , "version" .= ("0.1.1" :: String)
    , "providerConfigured" .= configured
    , "nemotronConfigured" .= configured
    ]

runChat :: ChatRequest -> IO ChatResponse
runChat request = do
  configured <- providerConfigured
  if not configured
    then pure (ChatResponse False "Configure the NVIDIA API key with llambda-local-connector configure API_KEY." "Provider not configured")
    else do
      exe <- getExecutablePath
      dir <- configDirectory
      let nemotron = takeDirectory exe </> "nemotron.exe"
      exists <- doesFileExist nemotron
      if not exists
        then pure (ChatResponse False "nemotron.exe is missing from the connector package." "Runtime missing")
        else do
          outcome <- try (readCreateProcessWithExitCode ((proc nemotron ["--chat", message request]) { cwd = Just dir }) "") :: IO (Either SomeException (ExitCode, String, String))
          pure $ case outcome of
            Left err -> ChatResponse False (show err) "Request failed"
            Right (ExitSuccess, out, _) -> ChatResponse True (trim out) "Ready"
            Right (_, out, err) -> ChatResponse False (trim (if null err then out else err)) "Request failed"

providerConfigured :: IO Bool
providerConfigured = do
  dir <- configDirectory
  doesFileExist (dir </> "nvidia-api-key.local.txt")

configDirectory :: IO FilePath
configDirectory = getXdgDirectory XdgConfig "llambda"

receiveRequest :: Socket -> IO (Maybe (B8.ByteString, B8.ByteString, [(B8.ByteString, B8.ByteString)], BS.ByteString))
receiveRequest conn = gather BS.empty
  where
    gather acc = do
      chunk <- recv conn 8192
      if BS.null chunk
        then pure Nothing
        else do
          let allBytes = acc <> chunk
          case splitHeaders allBytes of
            Nothing -> gather allBytes
            Just (headBytes, body0) -> do
              let ls = B8.split '\n' (stripCR headBytes)
              case ls of
                [] -> pure Nothing
                requestLine : headerLines -> do
                  let parts = B8.words requestLine
                      headers = mapMaybeHeader headerLines
                      contentLength = readLength headers
                  body <- receiveBody conn contentLength body0
                  pure $ case parts of
                    method : path : _ -> Just (method, path, headers, body)
                    _ -> Nothing

splitHeaders :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
splitHeaders bytes = do
  index <- findSubsequence "\r\n\r\n" bytes
  pure (BS.take index bytes, BS.drop (index + 4) bytes)

findSubsequence :: BS.ByteString -> BS.ByteString -> Maybe Int
findSubsequence needle haystack = find (\i -> needle `BS.isPrefixOf` BS.drop i haystack) [0 .. BS.length haystack - BS.length needle]

stripCR :: BS.ByteString -> BS.ByteString
stripCR = BS.filter (/= 13)

mapMaybeHeader :: [B8.ByteString] -> [(B8.ByteString, B8.ByteString)]
mapMaybeHeader = foldr add []
  where
    add line acc = case B8.break (== ':') line of
      (name, value) | not (B8.null value) -> (B8.map toLower name, B8.dropWhile (== ' ') (B8.drop 1 value)) : acc
      _ -> acc

readLength :: [(B8.ByteString, B8.ByteString)] -> Int
readLength headers = fromMaybe 0 $ do
  raw <- lookup "content-length" headers
  fst <$> B8.readInt raw

receiveBody :: Socket -> Int -> BS.ByteString -> IO BS.ByteString
receiveBody conn expected initial
  | BS.length initial >= expected = pure (BS.take expected initial)
  | otherwise = do
      more <- recv conn (expected - BS.length initial)
      if BS.null more then pure initial else receiveBody conn expected (initial <> more)

allowedOrigin :: [(B8.ByteString, B8.ByteString)] -> Maybe B8.ByteString
allowedOrigin headers = do
  origin <- lookup "origin" headers
  if origin == "https://llambda.net" || ".llambda.pages.dev" `B8.isSuffixOf` origin || origin == "http://localhost:8788"
    then Just origin
    else Nothing

sendJson :: ToJSON a => Socket -> Int -> Maybe B8.ByteString -> a -> IO ()
sendJson conn code origin value = do
  let body = BL.toStrict (encode value)
  sendAll conn (responseHead code origin "application/json; charset=utf-8" (BS.length body) <> body)

sendEmpty :: Socket -> Int -> Maybe B8.ByteString -> IO ()
sendEmpty conn code origin = sendAll conn (responseHead code origin "text/plain" 0)

responseHead :: Int -> Maybe B8.ByteString -> B8.ByteString -> Int -> BS.ByteString
responseHead code origin contentType contentLength = B8.concat
  [ "HTTP/1.1 ", B8.pack (show code), " ", statusText code, "\r\n"
  , "Content-Type: ", contentType, "\r\n"
  , "Content-Length: ", B8.pack (show contentLength), "\r\n"
  , "Connection: close\r\n"
  , cors origin
  , "\r\n"
  ]

cors :: Maybe B8.ByteString -> B8.ByteString
cors Nothing = ""
cors (Just origin) = B8.concat
  [ "Access-Control-Allow-Origin: ", origin, "\r\n"
  , "Access-Control-Allow-Methods: GET, POST, OPTIONS\r\n"
  , "Access-Control-Allow-Headers: Content-Type, Authorization\r\n"
  , "Vary: Origin\r\n"
  ]

statusText :: Int -> B8.ByteString
statusText 200 = "OK"
statusText 204 = "No Content"
statusText 400 = "Bad Request"
statusText 404 = "Not Found"
statusText _ = "Internal Server Error"

trim :: String -> String
trim = reverse . dropWhile (`elem` ['\r', '\n', ' ', '\t']) . reverse . dropWhile (`elem` ['\r', '\n', ' ', '\t'])
