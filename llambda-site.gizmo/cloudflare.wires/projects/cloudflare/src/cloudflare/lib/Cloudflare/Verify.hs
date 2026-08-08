module Cloudflare.Verify where

import Control.Concurrent
import Data.List

import Cloudflare.Process
import Cloudflare.Result

verifyPublicUrl :: FilePath -> String -> IO Result
verifyPublicUrl workingDirectory url = do
  result <- runCommandIn workingDirectory "cmd" ["/c", "curl", "-I", "-L", url]

  if not (commandSucceeded result)
    then pure (Failed (renderCommandResult result))
    else
      let out = stdOutText result
          acceptable =
            any (`isInfixOf` out)
              [ "HTTP/1.1 200"
              , "HTTP/2 200"
              , "HTTP/3 200"
              , "HTTP/1.1 301"
              , "HTTP/2 301"
              , "HTTP/1.1 302"
              , "HTTP/2 302"
              , "HTTP/1.1 304"
              , "HTTP/2 304"
              , "HTTP/1.1 308"
              , "HTTP/2 308"
              ]
      in if acceptable
           then pure (Ok out)
           else pure (Failed ("Unexpected HTTP response:\n" ++ out))

verifyPublicUrlContainsAfter :: Int -> FilePath -> String -> String -> IO Result
verifyPublicUrlContainsAfter seconds workingDirectory url marker = do
  threadDelay (seconds * 1000000)
  result <- runCommandIn workingDirectory "cmd" ["/c", "curl", "-L", url]
  if not (commandSucceeded result)
    then pure (Failed (renderCommandResult result))
    else
      let out = stdOutText result
      in if marker `isInfixOf` out
           then pure (Ok ("Verified public page contains marker: " ++ marker))
           else pure (Failed ("Public page did not contain marker: " ++ marker ++ "\n" ++ out))
