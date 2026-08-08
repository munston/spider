{-# LANGUAGE OverloadedStrings #-}

-- | The MCP surface the web agent reads the inbox through.
--
-- This is JSON-RPC 2.0 over the connector's existing local HTTP listener rather
-- than a stdio server. A stdio MCP server is the conventional local shape, but
-- the reader here runs in a browser on the site and cannot spawn or speak to a
-- child process; it already reaches the connector over 127.0.0.1 for /health and
-- /chat, so the inbox is offered the same way and inherits the same CORS.
--
-- Only reading is exposed. Leaving a message is a local act, over the REPL or a
-- command line call, and deliberately has no route here.
module InboxMcp where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Text as Text
import qualified Inbox
import qualified Landing

protocolVersion :: String
protocolVersion = "2024-11-05"

-- | Answer one JSON-RPC request.
--
-- A request without an id is a notification, which takes no reply; that is
-- reported as Nothing rather than as an empty response body.
handleRpc :: Value -> IO (Maybe Value)
handleRpc request = case request of
  Object o -> do
    let method = textField "method" o
        rpcId = KeyMap.lookup "id" o
    case rpcId of
      Nothing -> pure Nothing
      Just theId -> Just <$> respond theId method o
  _ -> pure (Just (rpcError Null (-32600) "invalid request"))

respond :: Value -> String -> Object -> IO Value
respond theId method o = case method of
  "initialize" ->
    pure $
      rpcResult
        theId
        ( object
            [ "protocolVersion" .= protocolVersion,
              "capabilities" .= object ["tools" .= object []],
              "serverInfo" .= object ["name" .= ("llambda-connector-inbox" :: String), "version" .= ("0.1.0" :: String)]
            ]
        )
  "tools/list" -> pure (rpcResult theId (object ["tools" .= [inboxListTool, resultsListTool]]))
  "tools/call" -> callTool theId o
  "ping" -> pure (rpcResult theId (object []))
  _ -> pure (rpcError theId (-32601) ("method not found: " ++ method))

-- | The single tool: read what the local side has left.
inboxListTool :: Value
inboxListTool =
  object
    [ "name" .= ("inbox_list" :: String),
      "description"
        .= ( "List messages left locally for the web agent. The local side writes \
             \these over the connector REPL or a command line call; this inbox is \
             \read only and cannot be written to over MCP."
             :: String
           ),
      "inputSchema"
        .= object
          [ "type" .= ("object" :: String),
            "properties" .= object [],
            "additionalProperties" .= False
          ]
    ]

-- | Landing results, which the browser also uploads to the llambda interaction.
resultsListTool :: Value
resultsListTool =
  object
    [ "name" .= ("results_list" :: String),
      "description"
        .= ( "List results of patches landed and compiled on this machine, with any compiler diagnostics. Read only."
             :: String
           ),
      "inputSchema"
        .= object
          [ "type" .= ("object" :: String),
            "properties" .= object [],
            "additionalProperties" .= False
          ]
    ]

callTool :: Value -> Object -> IO Value
callTool theId o =
  case KeyMap.lookup "params" o of
    Just (Object params) -> case textField "name" params of
      "inbox_list" -> do
        messages <- Inbox.readMessages
        pure (rpcResult theId (toolText (renderMessages messages)))
      "results_list" -> do
        results <- Landing.readResults
        pure (rpcResult theId (toolText (Landing.renderResults results)))
      other -> pure (rpcError theId (-32602) ("unknown tool: " ++ other))
    _ -> pure (rpcError theId (-32602) "tools/call requires params")

-- | MCP tool results are content blocks, not bare JSON.
toolText :: String -> Value
toolText body =
  object
    [ "content" .= [object ["type" .= ("text" :: String), "text" .= body]],
      "isError" .= False
    ]

renderMessages :: [Inbox.Message] -> String
renderMessages [] = "The local inbox is empty."
renderMessages messages = unlines (map renderMessage messages)

renderMessage :: Inbox.Message -> String
renderMessage m =
  "["
    ++ show (Inbox.messageId m)
    ++ "] "
    ++ Inbox.messageAt m
    ++ " from "
    ++ Inbox.messageFrom m
    ++ ": "
    ++ Inbox.messageText m

rpcResult :: Value -> Value -> Value
rpcResult theId payload =
  object ["jsonrpc" .= ("2.0" :: String), "id" .= theId, "result" .= payload]

rpcError :: Value -> Int -> String -> Value
rpcError theId code message =
  object
    [ "jsonrpc" .= ("2.0" :: String),
      "id" .= theId,
      "error" .= object ["code" .= code, "message" .= message]
    ]

textField :: Key -> Object -> String
textField key o = case KeyMap.lookup key o of
  Just (String value) -> Text.unpack value
  _ -> ""
