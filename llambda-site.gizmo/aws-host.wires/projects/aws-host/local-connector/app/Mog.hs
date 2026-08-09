-- | A deliberately small compiler assistant: one live BYOK Nemotron turn,
-- followed by one signed advisory message. It never edits, retries or lands.
module Mog where

import Control.Exception
import Data.List
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.Process
import qualified SignedMessages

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
  executable <- getExecutablePath
  let nemotron = takeDirectory executable </> "nemotron.exe"
  present <- doesFileExist nemotron
  if not present
    then pure "Nemotron compiler assistance unavailable: nemotron.exe is missing from the connector package."
    else do
      outcome <-
        try
          ( readCreateProcessWithExitCode
              ((proc nemotron ["--chat", compilePrompt summary diagnostics]) {cwd = Just (takeDirectory nemotron)})
              ""
          ) :: IO (Either SomeException (ExitCode, String, String))
      pure $ case outcome of
        Left problem -> "Nemotron compiler assistance failed: " ++ show problem
        Right (ExitSuccess, out, _) -> trim out
        Right (_, out, err) -> "Nemotron compiler assistance failed: " ++ trim (if null err then out else err)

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
