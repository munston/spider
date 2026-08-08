{-# LANGUAGE TypeFamilies #-}
module Transport.TCP
  where

import Transport
import DaemonTransportVerification
import ServerLib
import qualified Transport.TcpWire as Wire

import qualified Network.Socket as NS

data TcpStart
  = TcpServer { tcpPort :: Int }
  | TcpClient { tcpHost :: String, tcpPort :: Int }
  deriving (Read, Show)

data TcpH =
  TcpH
    { tcpSock :: NS.Socket
    }

instance Transport TcpH where
  type StartConfig TcpH = TcpStart

  start cfg =
    case cfg of
      TcpServer port -> startServer port
      TcpClient host port -> startClient host port

  send h s =
    Wire.sendFramed (tcpSock h) (Wire.encodeText s)

  receive h = do
    m <- Wire.recvFramed (tcpSock h)
    case m of
      Nothing -> pure Nothing
      Just bs -> pure (Just (Wire.decodeText bs))

  stop h =
    NS.close (tcpSock h)

instance Server TcpH where
  respond = respondVerification

startServer :: Int -> IO TcpH
startServer port = do
  NS.withSocketsDo $ do
    listenSock <- NS.socket NS.AF_INET NS.Stream NS.defaultProtocol
    NS.setSocketOption listenSock NS.ReuseAddr 1
    NS.bind listenSock (NS.SockAddrInet (fromIntegral port) (NS.tupleToHostAddress (0, 0, 0, 0)))
    NS.listen listenSock 1
    (conn, _peer) <- NS.accept listenSock
    NS.setSocketOption conn NS.NoDelay 1
    NS.close listenSock
    pure (TcpH conn)

startClient :: String -> Int -> IO TcpH
startClient host port = do
  NS.withSocketsDo $ do
    ais <- NS.getAddrInfo Nothing (Just host) (Just (show port))
    case ais of
      [] -> ioError (userError "TcpClient: no address info")
      ai : _ -> do
        sock <- NS.socket (NS.addrFamily ai) NS.Stream NS.defaultProtocol
        NS.connect sock (NS.addrAddress ai)
        NS.setSocketOption sock NS.NoDelay 1
        pure (TcpH sock)
