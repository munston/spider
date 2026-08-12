module Merlin.Types where

data Severity = Info | Warning | Error deriving (Eq, Ord, Show)

data Issue = Issue FilePath Int Severity String String deriving (Eq, Show)

data Report = Report FilePath Int [Issue] deriving (Eq, Show)

data VerifiedRoute = VerifiedRoute
  { routeOption :: String,
    routeArgs :: [String],
    routePrecog :: String
  }
  deriving (Eq, Show)

data RouteOptout = RouteOptout
  { routeOptoutOption :: String,
    routeOptoutReason :: String
  }
  deriving (Eq, Show)
