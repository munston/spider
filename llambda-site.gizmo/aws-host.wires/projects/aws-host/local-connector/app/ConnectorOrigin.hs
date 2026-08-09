{-# LANGUAGE OverloadedStrings #-}

module ConnectorOrigin where

import qualified Data.ByteString.Char8 as B8

allowedOrigin :: [(B8.ByteString, B8.ByteString)] -> Maybe B8.ByteString
allowedOrigin headers = do
  origin <- lookup "origin" headers
  if originAllowed origin then Just origin else Nothing

originAllowed :: B8.ByteString -> Bool
originAllowed origin =
  origin == "http://localhost:8788"
    || origin == "http://127.0.0.1:8788"
    || case B8.stripPrefix "https://" origin of
      Nothing -> False
      Just host ->
        host == "llambda.net"
          || host == "www.llambda.net"
          || validSubdomainOf "llambda.net" host
          || validSubdomainOf "llambda.pages.dev" host

validSubdomainOf :: B8.ByteString -> B8.ByteString -> Bool
validSubdomainOf parent host =
  case B8.stripSuffix (B8.cons '.' parent) host of
    Nothing -> False
    Just prefix -> not (B8.null prefix) && all validLabel (B8.split '.' prefix)

validLabel :: B8.ByteString -> Bool
validLabel label =
  not (B8.null label)
    && B8.head label /= '-'
    && B8.last label /= '-'
    && B8.all validHostCharacter label

validHostCharacter :: Char -> Bool
validHostCharacter character =
  character == '-'
    || character >= 'a' && character <= 'z'
    || character >= '0' && character <= '9'

originRequired :: B8.ByteString -> B8.ByteString -> Bool
originRequired method path = not (method == "GET" && path == "/health")

originAuthorized :: B8.ByteString -> B8.ByteString -> [(B8.ByteString, B8.ByteString)] -> Bool
-- LLAMBDA-DESIGN:CONN-ORIGIN-GATE
originAuthorized method path headers =
  not (originRequired method path) || maybe False (const True) (allowedOrigin headers)
