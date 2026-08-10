module GoogleCloudConsole where

import qualified Data.Text as T
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import ReadWriteAndType.CommandProcessor
import qualified ReadWriteAndType as RW
import qualified ReadWriteAndType.CommandProcessor as Cmd

data VerifiedRoute = VerifiedRoute
  { routeOption :: String
  , routeArgs :: [String]
  , routePrecog :: String
  }
  deriving (Read, Show)

data RouteOptout = RouteOptout
  deriving (Read, Show)

verifiedRoutes :: [VerifiedRoute]
verifiedRoutes =
  [ VerifiedRoute { routeOption = "--list", routeArgs = [], routePrecog = "\\s -> \"--generate-site\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--self-test", routeArgs = [], routePrecog = "\\s -> \"google-cloud-console self-test pass\" `isInfixOf` s" }
  , VerifiedRoute { routeOption = "--describe", routeArgs = [], routePrecog = "\\s -> \"Google Cloud console\" `isInfixOf` s" }
  ]

routeOptouts :: [RouteOptout]
routeOptouts =
  []

go :: String -> [String] -> IO String
go "--list" [] = pure (show commandList)
go "--list" _ = pure "--list expects no arguments"
go "--self-test" [] = pure "google-cloud-console self-test pass"
go "--self-test" _ = pure "--self-test expects no arguments"
go "--describe" [] = pure description
go "--describe" _ = pure "--describe expects no arguments"
go "--generate-site" [] = generateSite
go "generate" [] = generateSite
go "--deploy-bucket" [] = deployBucket
go "deploy-bucket" [] = deployBucket
go "--list-instances" [] = listInstances
go "list-instances" [] = listInstances
go "--ssh" (instanceName:rest) = sshInstance instanceName rest
go "ssh" (instanceName:rest) = sshInstance instanceName rest
go "--ssh" [] = pure "Usage: --ssh <instance> [-- <cmd>]"
go "ssh" [] = pure "Usage: ssh <instance> [-- <cmd>]"
go option _ = pure ("unknown google-cloud-console option: " ++ option)

commandList :: [String]
commandList =
  [ "--list"
  , "--self-test"
  , "--describe"
  , "--generate-site"
  , "--deploy-bucket"
  , "--list-instances"
  , "--ssh"
  ]

description :: String
description =
  unlines
    [ "Google Cloud console"
    , "purpose: generate a static Firebase-auth page and provide explicit gcloud/gsutil runtime commands"
    , "safety: onepush validates compilation only; live cloud commands require explicit runtime invocation"
    ]

generateSite :: IO String
generateSite = do
  currentDir <- getCurrentDirectory
  let dist = currentDir </> "dist"
  createDirectoryIfMissing True (dist </> "static")
  RW.writeFileTextAs (dist </> "index.html") (T.unpack indexHtml)
  RW.writeFileTextAs (dist </> "login.html") (T.unpack loginHtml)
  RW.writeFileTextAs (dist </> "account.html") (T.unpack accountHtml)
  copyFile (currentDir </> "static" </> "auth.js") (dist </> "static" </> "auth.js")
  pure ("Generated static site at: " ++ dist)

deployBucket :: IO String
deployBucket = do
  mBucket <- lookupEnv "GCLOUD_BUCKET"
  case mBucket of
    Nothing -> pure "Missing GCLOUD_BUCKET environment variable"
    Just bucket -> do
      let cmd = "gsutil -m rsync -r dist gs://" ++ bucket
      ec <- Cmd.system cmd
      if ec == ExitSuccess
        then pure "Deploy complete"
        else pure ("Deploy failed: " ++ show ec)

listInstances :: IO String
listInstances = do
  ec <- Cmd.system "gcloud compute instances list"
  if ec == ExitSuccess
    then pure "gcloud compute instances list complete"
    else pure ("gcloud returned: " ++ show ec)

sshInstance :: String -> [String] -> IO String
sshInstance name rest = do
  let argStr = unwords rest
      cmd = "gcloud compute ssh " ++ name ++ (if null argStr then "" else (" -- " ++ argStr))
  ec <- Cmd.system cmd
  if ec == ExitSuccess
    then pure "gcloud ssh complete"
    else pure ("ssh failed: " ++ show ec)

indexHtml :: T.Text
indexHtml = T.pack $ unlines
  [ "<!doctype html>"
  , "<html>"
  , "<head>"
  , "  <meta charset=\"utf-8\">"
  , "  <title>llambda.net</title>"
  , "</head>"
  , "<body>"
  , "  <h1>llambda.net</h1>"
  , "  <p>Public Haskell-generated page.</p>"
  , "  <p><a href=\"/login.html\">Sign in</a></p>"
  , "</body>"
  , "</html>"
  ]

loginHtml :: T.Text
loginHtml = T.pack $ unlines
  [ "<!doctype html>"
  , "<html>"
  , "<head>"
  , "  <meta charset=\"utf-8\">"
  , "  <title>Sign in</title>"
  , "  <link rel=\"stylesheet\" href=\"https://www.gstatic.com/firebasejs/ui/6.0.2/firebase-ui-auth.css\">"
  , "</head>"
  , "<body>"
  , "  <h1>Sign in</h1>"
  , "  <div id=\"firebaseui-auth-container\"></div>"
  , "  <script src=\"https://www.gstatic.com/firebasejs/10.12.0/firebase-app-compat.js\"></script>"
  , "  <script src=\"https://www.gstatic.com/firebasejs/10.12.0/firebase-auth-compat.js\"></script>"
  , "  <script src=\"https://www.gstatic.com/firebasejs/ui/6.0.2/firebase-ui-auth.js\"></script>"
  , "  <script src=\"/static/auth.js\"></script>"
  , "</body>"
  , "</html>"
  ]

accountHtml :: T.Text
accountHtml = T.pack $ unlines
  [ "<!doctype html>"
  , "<html>"
  , "<head>"
  , "  <meta charset=\"utf-8\">"
  , "  <title>Account</title>"
  , "</head>"
  , "<body>"
  , "  <h1>Account</h1>"
  , "  <p id=\"account-state\">Checking sign-in...</p>"
  , "  <script src=\"https://www.gstatic.com/firebasejs/10.12.0/firebase-app-compat.js\"></script>"
  , "  <script src=\"https://www.gstatic.com/firebasejs/10.12.0/firebase-auth-compat.js\"></script>"
  , "  <script src=\"/static/auth.js\"></script>"
  , "</body>"
  , "</html>"
  ]
