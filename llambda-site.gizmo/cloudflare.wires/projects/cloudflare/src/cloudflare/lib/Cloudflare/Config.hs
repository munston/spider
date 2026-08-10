module Cloudflare.Config where

import System.Environment
import System.Directory
import System.FilePath
import qualified ReadWriteAndType as RW

data CloudflareConfig = CloudflareConfig
  { cfAccountId :: String
  , cfApiTokenPresent :: Bool
  , cfProjectName :: String
  , cfProductionBranch :: String
  , cfPublicUrl :: String
  , cfWorkingDirectory :: FilePath
  } deriving (Show, Eq)

requireEnv :: String -> IO (Either String String)
requireEnv name = do
  value <- lookupEnv name
  case value of
    Nothing -> pure (Left ("Missing environment variable: " ++ name))
    Just "" -> pure (Left ("Empty environment variable: " ++ name))
    Just x -> pure (Right x)

optionalEnv :: String -> String -> IO String
optionalEnv name fallback = do
  value <- lookupEnv name
  pure $ case value of
    Nothing -> fallback
    Just "" -> fallback
    Just x -> x

loadConfig :: FilePath -> IO (Either String CloudflareConfig)
loadConfig cwd = do
  account <- requireEnv "CLOUDFLARE_ACCOUNT_ID"
  token <- requireToken cwd
  project <- optionalEnv "CLOUDFLARE_PROJECT_NAME" "llambda"
  branch <- optionalEnv "CLOUDFLARE_PRODUCTION_BRANCH" "main"
  url <- optionalEnv "CLOUDFLARE_PUBLIC_URL" "https://llambda.net/"

  case (account, token) of
    (Right accountId, Right apiToken) -> do
      setEnv "CLOUDFLARE_API_TOKEN" apiToken
      pure $ Right CloudflareConfig
        { cfAccountId = accountId
        , cfApiTokenPresent = True
        , cfProjectName = project
        , cfProductionBranch = branch
        , cfPublicUrl = url
        , cfWorkingDirectory = cwd
        }
    (Left e, _) -> pure (Left e)
    (_, Left e) -> pure (Left e)

requireToken :: FilePath -> IO (Either String String)
requireToken cwd = do
  found <- firstExistingFile
    [ cwd </> "API_key.txt"
    , cwd </> ".." </> ".." </> "API_key.txt"
    ]
  case found of
    Nothing -> pure (Left "Missing Cloudflare token file: API_key.txt")
    Just path -> do
      tokenText <- RW.readFileStrict path
      let token = trim tokenText
      if null token
        then pure (Left ("Empty Cloudflare token file: " ++ path))
        else pure (Right token)

firstExistingFile :: [FilePath] -> IO (Maybe FilePath)
firstExistingFile [] = pure Nothing
firstExistingFile (path:rest) = do
  exists <- doesFileExist path
  if exists
    then pure (Just path)
    else firstExistingFile rest

trim :: String -> String
trim = reverse . dropWhile isSpaceChar . reverse . dropWhile isSpaceChar

isSpaceChar :: Char -> Bool
isSpaceChar c = c == ' ' || c == '\t' || c == '\r' || c == '\n'
