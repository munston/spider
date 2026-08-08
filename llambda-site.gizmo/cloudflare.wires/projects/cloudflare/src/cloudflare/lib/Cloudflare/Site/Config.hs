module Cloudflare.Site.Config where

import System.Environment

data SiteConfig = SiteConfig
  { siteTitle :: String
  , publicMarker :: String
  , firebaseApiKey :: String
  , firebaseAuthDomain :: String
  , firebaseProjectId :: String
  , firebaseStorageBucket :: String
  , firebaseMessagingSenderId :: String
  , firebaseAppId :: String
  , firebaseMeasurementId :: String
  } deriving (Show, Eq)

defaultSiteConfig :: SiteConfig
defaultSiteConfig =
  SiteConfig
    { siteTitle = "llambda.net"
    , publicMarker = "llambda.net generated Haskell Cloudflare site"
    , firebaseApiKey = "AIzaSyCFTvloNhankB205Wm1RSONV-A0CwkVP44"
    , firebaseAuthDomain = "llambda-70ed3.firebaseapp.com"
    , firebaseProjectId = "llambda-70ed3"
    , firebaseStorageBucket = "llambda-70ed3.firebasestorage.app"
    , firebaseMessagingSenderId = "447855018487"
    , firebaseAppId = "1:447855018487:web:db4343c0dae861efe56ef2"
    , firebaseMeasurementId = "G-KKV8N19C9M"
    }

loadSiteConfig :: IO SiteConfig
loadSiteConfig = do
  apiKey <- optionalEnv "FIREBASE_API_KEY" (firebaseApiKey defaultSiteConfig)
  authDomain <- optionalEnv "FIREBASE_AUTH_DOMAIN" (firebaseAuthDomain defaultSiteConfig)
  projectId <- optionalEnv "FIREBASE_PROJECT_ID" (firebaseProjectId defaultSiteConfig)
  storageBucket <- optionalEnv "FIREBASE_STORAGE_BUCKET" (firebaseStorageBucket defaultSiteConfig)
  messagingSenderId <- optionalEnv "FIREBASE_MESSAGING_SENDER_ID" (firebaseMessagingSenderId defaultSiteConfig)
  appId <- optionalEnv "FIREBASE_APP_ID" (firebaseAppId defaultSiteConfig)
  measurementId <- optionalEnv "FIREBASE_MEASUREMENT_ID" (firebaseMeasurementId defaultSiteConfig)
  pure defaultSiteConfig
    { firebaseApiKey = apiKey
    , firebaseAuthDomain = authDomain
    , firebaseProjectId = projectId
    , firebaseStorageBucket = storageBucket
    , firebaseMessagingSenderId = messagingSenderId
    , firebaseAppId = appId
    , firebaseMeasurementId = measurementId
    }

optionalEnv :: String -> String -> IO String
optionalEnv name fallback = do
  value <- lookupEnv name
  pure $ case value of
    Nothing -> fallback
    Just "" -> fallback
    Just x -> x
