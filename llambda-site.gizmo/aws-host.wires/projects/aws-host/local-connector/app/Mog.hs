{-# LANGUAGE OverloadedStrings #-}

-- | A deliberately small compiler assistant: one live BYOK Nemotron turn,
-- followed by one signed advisory message. It never edits, retries or lands.
module Mog where

import Control.Exception
import Data.Aeson
import Data.Aeson.Types
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.List
import qualified Data.Text as T
import Network.HTTP.Client
import Network.HTTP.Client.TLS
import Network.HTTP.Types.Header
import Network.HTTP.Types.Status
import System.Directory
import System.FilePath
import qualified SignedMessages

newtype NvidiaResponse = NvidiaResponse T.Text

instance FromJSON NvidiaResponse where
  parseJSON = withObject "NvidiaResponse" $ \response -> do
    choices <- response .: "choices" :: Parser [Value]
    case choices of
      [] -> fail "response contained no choices"
      choiceValue : _ -> do
        messageValue <- withObject "choice" (.: "message") choiceValue
        content <- withObject "message" (.: "content") messageValue
        pure (NvidiaResponse content)

adviseCompileFailure :: String -> Int -> Maybe String -> String -> [String] -> IO ()
adviseCompileFailure interaction resultId patchId summary diagnostics = do
  response <- oneShotCompileAdvice summary diagnostics
  let body =
        unlines
          [ "MOG_COMPILE_ASSIST_V1",
            "result_id: " ++ show resultId,
            "patch_id: " ++ maybe "-" id patchId,
            "attempts: 1",
            "This is advisory context only. No edit or landing was performed by the mog.",
            "response:",
            response
          ]
  _ <- SignedMessages.leaveMessageFor interaction "mog-compile-assistant" body
  pure ()

oneShotCompileAdvice :: String -> [String] -> IO String
oneShotCompileAdvice summary diagnostics = do
  outcome <- try (callNemotron (compilePrompt summary diagnostics)) :: IO (Either SomeException (Either String String))
  pure $ case outcome of
    Left problem -> "Nemotron compiler assistance failed: " ++ show problem
    Right (Left problem) -> "Nemotron compiler assistance failed: " ++ problem
    Right (Right response) -> response

-- | The mog contains the one provider call it needs. It does not require or
-- ship the gremlins universe, Atlas, Dexter, or a separate nemotron executable.
callNemotron :: String -> IO (Either String String)
callNemotron prompt = do
  key <- readNemotronKey
  manager <- newManager tlsManagerSettings
  initial <- parseRequest "https://integrate.api.nvidia.com/v1/chat/completions"
  let body =
        encode
          ( object
              [ "model" .= ("nvidia/nemotron-3-super-120b-a12b" :: String),
                "messages" .= [object ["role" .= ("user" :: String), "content" .= prompt]],
                "max_tokens" .= (4096 :: Int),
                "temperature" .= (0.2 :: Double),
                "top_p" .= (0.95 :: Double),
                "stream" .= False,
                "chat_template_kwargs" .= object ["enable_thinking" .= False]
              ]
          )
      request =
        initial
          { method = "POST",
            requestHeaders = [(hAuthorization, BS.pack ("Bearer " ++ key)), (hContentType, "application/json")],
            responseTimeout = responseTimeoutMicro (5 * 60 * 1000000),
            requestBody = RequestBodyLBS body
          }
  response <- httpLbs request manager
  let code = statusCode (responseStatus response)
      responseBytes = responseBody response
  if code >= 300
    then pure (Left ("HTTP " ++ show code ++ ": " ++ take 4000 (BL.unpack responseBytes)))
    else pure $ case eitherDecode responseBytes of
      Left problem -> Left ("JSON decode failed: " ++ problem)
      Right (NvidiaResponse content) -> Right (trim (T.unpack content))

readNemotronKey :: IO String
readNemotronKey = do
  config <- getXdgDirectory XdgConfig "llambda"
  readFirstKey [config </> "providers" </> "nemotron.key", config </> "nvidia-api-key.local.txt"]

readFirstKey :: [FilePath] -> IO String
readFirstKey [] = fail "Nemotron BYOK key is not configured. Type nemotron in the connector REPL to add it."
readFirstKey (path : rest) = do
  present <- doesFileExist path
  if not present
    then readFirstKey rest
    else do
      value <- trim <$> readFile path
      if null value then readFirstKey rest else pure value

compilePrompt :: String -> [String] -> String
compilePrompt summary diagnostics =
  unlines
    [ "You are Nemotron acting as a minimal compiler assistant called a mog.",
      "Make exactly one attempt to diagnose and fix this compilation failure.",
      "Return exactly one JSON object with keys action, location, summary, path, and diff.",
      "Use action PATCH only when the diagnostic alone makes a minimal fix certain; otherwise use NEEDS-CONTEXT or CANNOT-FIX and leave path and diff empty.",
      "Never use import lists, import hiding, or module export lists. Do not use markdown fences or prose outside the JSON object.",
      "Landing summary: " ++ summary,
      "Compiler diagnostics:",
      intercalate "\n" diagnostics
    ]

trim :: String -> String
trim = dropWhileEnd (`elem` [' ', '\t', '\r', '\n']) . dropWhile (`elem` [' ', '\t', '\r', '\n'])
