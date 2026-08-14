{-# LANGUAGE OverloadedStrings #-}

-- | A deliberately small compiler assistant: one live BYOK Nemotron turn,
-- followed by one signed advisory message. It never edits, retries or lands.
module Mog where

import Control.Exception
import Control.Monad
import Data.Aeson
import Data.Aeson.Types
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.List
import qualified Data.Text as T
import System.Directory
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor
import qualified SignedMessages
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd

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

-- | One advisory turn, published beside the failure that prompted it.
--
-- The report is handed to 'publish' rather than sent anywhere directly, so the
-- mog needs no knowledge of how a landing reaches the account and Landing keeps
-- sole ownership of that. It also breaks the import cycle that calling back
-- into Landing would create.
--
-- What is published is the compiler's account and the mog's reading of it in
-- one artefact. Previously the advice went out as its own signed message, which
-- left a reader holding two objects to correlate by result id -- and put model
-- output quoting this codebase into the unencrypted channel, where the
-- diagnostics it was quoting had deliberately not been placed.
adviseCompileFailure :: (String -> [String] -> IO ()) -> Int -> Maybe String -> String -> [String] -> IO ()
adviseCompileFailure publish resultId patchId summary diagnostics = do
  response <- oneShotCompileAdvice resultId summary diagnostics
  publish
    ("mog advice for result " ++ show resultId ++ ": " ++ summary)
    ( diagnostics
        ++ [ "",
             "MOG_COMPILE_ASSIST_V1",
             "result_id: " ++ show resultId,
             "patch_id: " ++ maybe "-" id patchId,
             "attempts: 1",
             "This is advisory context only. No edit or landing was performed by the mog.",
             "response:"
           ]
        ++ lines response
    )

oneShotCompileAdvice :: Int -> String -> [String] -> IO String
oneShotCompileAdvice resultId summary diagnostics = do
  outcome <- try (callNemotron (show resultId) (compilePrompt summary diagnostics)) :: IO (Either SomeException (Either String String))
  pure $ case outcome of
    Left problem -> "Nemotron compiler assistance failed: " ++ show problem
    Right (Left problem) -> "Nemotron compiler assistance failed: " ++ problem
    Right (Right response) -> response

-- | The mog contains the one provider call it needs. It does not require or
-- ship the gremlins universe, Atlas, Dexter, or a separate nemotron executable.
callNemotron :: String -> String -> IO (Either String String)
-- The tag keeps one turn's scratch files clear of another's. Advisory turns are
-- started off the landing path and two failures close together overlap, so a
-- single fixed request.json would have each turn reading the other's answer or
-- deleting it mid-flight.
callNemotron tag prompt = do
  key <- readNemotronKey
  when (any (`elem` ['\r', '\n', '"']) key) (fail "Nemotron BYOK key contains unsupported characters")
  config <- getXdgDirectory XdgConfig "llambda"
  let work = config </> "mog"
      requestPath = work </> ("request-" ++ tag ++ ".json")
      responsePath = work </> ("response-" ++ tag ++ ".json")
      curlConfigPath = work </> ("curl-" ++ tag ++ ".config")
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
      curlConfig =
        unlines
          [ "silent",
            "show-error",
            "max-time = 300",
            "request = POST",
            "header = \"Authorization: Bearer " ++ key ++ "\"",
            "header = \"Content-Type: application/json\"",
            "data-binary = \"@" ++ curlPath requestPath ++ "\"",
            "output = \"" ++ curlPath responsePath ++ "\""
          ]
      cleanup = mapM_ removeIfPresent [requestPath, responsePath, curlConfigPath]
  createDirectoryIfMissing True work
  RW.writeFileLazyBytes requestPath body
  RW.writeFileTextAs curlConfigPath curlConfig
  flip finally cleanup $ do
    outcome <- Cmd.readCreateProcessWithExitCode (Cmd.proc "curl.exe" ["--config", curlConfigPath, "--write-out", "%{http_code}", "https://integrate.api.nvidia.com/v1/chat/completions"]) ""
    responsePresent <- doesFileExist responsePath
    -- Read strictly. RW.readFileLazyBytes is lazy, and the result below is returned
    -- inside pure, so nothing forced the contents before the cleanup in finally
    -- ran. Cleanup then tried to delete a file whose handle was still open,
    -- threw permission denied, and that exception replaced the model's answer --
    -- so a turn that had actually succeeded was mirrored as a failure.
    responseBytes <- if responsePresent then BL.fromStrict <$> RW.readFileBytes responsePath else pure BL.empty
    let (exitCode, statusText, errorText) = outcome
        httpCode = take 3 (trim statusText)
    if exitCode /= ExitSuccess
      then pure (Left (trim (if null errorText then statusText else errorText)))
      else
        if null httpCode || head httpCode /= '2'
          then pure (Left ("HTTP " ++ httpCode ++ ": " ++ take 4000 (BL.unpack responseBytes)))
          else pure $ case eitherDecode responseBytes of
            Left problem -> Left ("JSON decode failed: " ++ problem)
            Right (NvidiaResponse content) -> Right (trim (T.unpack content))

curlPath :: FilePath -> FilePath
curlPath = map (\character -> if character == '\\' then '/' else character)

removeIfPresent :: FilePath -> IO ()
removeIfPresent path = do
  present <- doesFileExist path
  when present (removeFile path)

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
      value <- trim <$> RW.readFileStrict path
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
