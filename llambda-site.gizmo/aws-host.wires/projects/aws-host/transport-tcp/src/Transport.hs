{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
module Transport where

class ( Read (StartConfig h)
      , Show (StartConfig h)
      ) => Transport h where
  type StartConfig h
  start :: StartConfig h -> IO h
  send :: h -> String -> IO ()
  receive :: h -> IO (Maybe String)
  stop :: h -> IO ()