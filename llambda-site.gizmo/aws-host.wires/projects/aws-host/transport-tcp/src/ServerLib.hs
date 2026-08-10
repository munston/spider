{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE FlexibleContexts #-}
module ServerLib where

import Transport
import qualified ReadWriteAndType as RW

class Transport h => Server h where
  respond :: String -> String

runServer :: forall h. Server h => StartConfig h -> IO ()
runServer cfg =
  acceptLoop
  where
    acceptLoop :: IO ()
    acceptLoop = do
      h <- start @h cfg
      continue <- connectionLoop h
      if continue
        then acceptLoop
        else pure ()

    connectionLoop :: h -> IO Bool
    connectionLoop h = do
        m <- receive h
        case m of
          Nothing -> do
            stop h
            pure True
          Just x -> do
            let out = respond @h x
            if out == "__CLOSE__"
              then do
                send h "bye"
                stop h
                pure False
              else do
                send h out
                connectionLoop h

defaultMain :: forall h. Server h => IO ()
defaultMain = do
  sCfg <- RW.getLine
  let cfg = read sCfg :: StartConfig h
  runServer @h cfg
