{-# LANGUAGE BangPatterns #-}
module Transport.TcpWire
  where

import Data.Bits
import Data.Word
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB

encodeText :: String -> BS.ByteString
encodeText = BSC.pack

decodeText :: BS.ByteString -> String
decodeText = BSC.unpack

sendFramed :: NS.Socket -> BS.ByteString -> IO ()
sendFramed sock payload = do
  NSB.sendAll sock (word32BE (fromIntegral (BS.length payload)))
  NSB.sendAll sock payload

recvFramed :: NS.Socket -> IO (Maybe BS.ByteString)
recvFramed sock = do
  mLen <- recvExact sock 4
  case mLen of
    Nothing -> pure Nothing
    Just lenBs -> do
      let n = fromIntegral (beToWord32 lenBs) :: Int
      recvExact sock n

word32BE :: Word32 -> BS.ByteString
word32BE w =
  BS.pack
    [ fromIntegral (w `shiftR` 24)
    , fromIntegral (w `shiftR` 16)
    , fromIntegral (w `shiftR` 8)
    , fromIntegral w
    ]

beToWord32 :: BS.ByteString -> Word32
beToWord32 bs =
  case BS.unpack bs of
    [a, b, c, d] ->
      (fromIntegral a `shiftL` 24) .|.
      (fromIntegral b `shiftL` 16) .|.
      (fromIntegral c `shiftL` 8) .|.
      fromIntegral d
    _ -> 0

recvExact :: NS.Socket -> Int -> IO (Maybe BS.ByteString)
recvExact sock n =
  go BS.empty n
  where
    go !acc k
      | k <= 0 = pure (Just acc)
      | otherwise = do
          chunk <- NSB.recv sock k
          if BS.null chunk
            then pure Nothing
            else go (BS.append acc chunk) (k - BS.length chunk)
