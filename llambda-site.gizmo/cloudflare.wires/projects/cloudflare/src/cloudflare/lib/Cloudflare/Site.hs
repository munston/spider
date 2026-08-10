module Cloudflare.Site where

import Data.List
import System.Directory
import System.FilePath

import Cloudflare.Build
import Cloudflare.Config
import Cloudflare.Process
import Cloudflare.Result
import Cloudflare.Site.Config
import Cloudflare.Site.Generate
import Cloudflare.Verify
import Cloudflare.Wrangler
import qualified ReadWriteAndType as RW

checkCloudflare :: IO Result
checkCloudflare = do
  cwd <- getCurrentDirectory
  loaded <- loadConfig cwd
  case loaded of
    Left e ->
      pure (Failed e)
    Right cfg -> do
      result <- wranglerProjectList cfg
      if commandSucceeded result
        then pure (Ok "Wrangler can access Cloudflare Pages.")
        else pure (Failed (renderCommandResult result))

deploySite :: IO Result
deploySite = do
  cwd <- getCurrentDirectory
  loaded <- loadConfig cwd
  case loaded of
    Left e ->
      pure (Failed e)
    Right cfg -> do
      buildResult <- runNpmInstallAndBuildIfNeeded (cfWorkingDirectory cfg)
      case buildResult of
        Left e ->
          pure (Failed e)
        Right () -> do
          siteCfg <- loadSiteConfig
          deployDir <- generateStaticSite siteCfg
          deployResult <- wranglerDeployPages cfg deployDir
          if commandSucceeded deployResult
             then pure (Ok (unlines ["generated static site in " ++ deployDir, "PUBLIC_URL: " ++ cfPublicUrl cfg, renderCommandResult deployResult]))
            else pure (Failed (renderCommandResult deployResult))

generateSite :: IO Result
generateSite = do
  siteCfg <- loadSiteConfig
  deployDir <- generateStaticSite siteCfg
  localResult <- verifyLocalGeneratedSite deployDir siteCfg
  case localResult of
    Ok _ -> pure (Ok ("generated static site in " ++ deployDir))
    Failed msg -> pure (Failed msg)

checkProforma :: IO Result
checkProforma = do
  result <- checkSiteProforma
  pure (Ok result)

listDeployments :: IO Result
listDeployments = do
  cwd <- getCurrentDirectory
  loaded <- loadConfig cwd
  case loaded of
    Left e ->
      pure (Failed e)
    Right cfg -> do
      result <- wranglerDeploymentListJson cfg
      if commandSucceeded result
        then pure (Ok (stdOutText result))
        else pure (Failed (renderCommandResult result))

verifySite :: IO Result
verifySite = do
  cwd <- getCurrentDirectory
  loaded <- loadConfig cwd
  case loaded of
    Left e ->
      pure (Failed e)
    Right cfg ->
      verifyPublicUrl (cfWorkingDirectory cfg) (cfPublicUrl cfg)

deployCogSite :: IO Result
deployCogSite = do
  cwd <- getCurrentDirectory
  loaded <- loadConfig cwd
  case loaded of
    Left e ->
      pure (Failed e)
    Right cfg -> do
      siteCfg <- loadSiteConfig
      deployDir <- generateStaticSite siteCfg
      localResult <- verifyLocalGeneratedSite deployDir siteCfg
      ensureResult <- ensurePagesProject cfg
      case (localResult, ensureResult) of
        (Failed msg, _) ->
          pure (Failed msg)
        (_, Failed msg) ->
          pure (Failed msg)
        (Ok _, Ok _) -> do
          deployResult <- wranglerDeployPages cfg deployDir
          if not (commandSucceeded deployResult)
            then pure (Failed (renderCommandResult deployResult))
            else do
              indexResult <- verifyPublicUrlContainsAfter 15 (cfWorkingDirectory cfg) (pagesProjectUrl cfg) (publicMarker siteCfg)
              loginResult <- verifyPublicUrlContainsAfter 0 (cfWorkingDirectory cfg) (pagesProjectUrl cfg ++ "login.html") "login-form"
              authResult <- verifyPublicUrlContainsAfter 0 (cfWorkingDirectory cfg) (pagesProjectUrl cfg ++ "static/auth.js") "firebase.initializeApp"
              case (indexResult, loginResult, authResult) of
                (Ok _, Ok _, Ok _) -> pure (Ok (unlines ["cloudflare deploy cog pass", publicMarker siteCfg, "login-form", "firebase.initializeApp"]))
                (Failed msg, _, _) -> pure (Failed msg)
                (_, Failed msg, _) -> pure (Failed msg)
                (_, _, Failed msg) -> pure (Failed msg)

verifyLocalGeneratedSite :: FilePath -> SiteConfig -> IO Result
verifyLocalGeneratedSite deployDir siteCfg = do
  indexText <- RW.readFileStrict (deployDir </> "index.html")
  downloadsText <- RW.readFileStrict (deployDir </> "downloads.html")
  loginText <- RW.readFileStrict (deployDir </> "login.html")
  authText <- RW.readFileStrict (deployDir </> "static" </> "auth.js")
  chatText <- RW.readFileStrict (deployDir </> "static" </> "chat.js")
  accountExists <- doesFileExist (deployDir </> "account.html")
  authExists <- doesFileExist (deployDir </> "static" </> "auth.js")
  let checks =
        [ publicMarker siteCfg `isInfixOf` indexText
        , "login-form" `isInfixOf` loginText
        , "login-email" `isInfixOf` loginText
        , "firebase.initializeApp" `isInfixOf` authText
        , "new firebase.auth.GoogleAuthProvider" `isInfixOf` authText
        , "signInWithEmailAndPassword" `isInfixOf` authText
        , "createUserWithEmailAndPassword" `isInfixOf` authText
        , "Windows local connector not found" `isInfixOf` chatText
        , "127.0.0.1:48731" `isInfixOf` chatText
        , "connector.origin + '/chat'" `isInfixOf` chatText
        , "llambda-local-connector.msix" `isInfixOf` downloadsText
        , accountExists
        , authExists
        ]
  if and checks
    then pure (Ok "generated static site verified locally")
    else pure (Failed "generated static site did not contain expected files or text")

ensurePagesProject :: CloudflareConfig -> IO Result
ensurePagesProject cfg = do
  result <- wranglerCreatePagesProject cfg
  if commandSucceeded result || alreadyExists result
    then pure (Ok "Cloudflare Pages project is available.")
    else pure (Failed (renderCommandResult result))

alreadyExists :: CommandResult -> Bool
alreadyExists result =
  let output = stdOutText result ++ stdErrText result
      lowerOutput = map lowerChar output
  in "already exists" `isInfixOf` lowerOutput

lowerChar :: Char -> Char
lowerChar char
  | char >= 'A' && char <= 'Z' = toEnum (fromEnum char + 32)
  | otherwise = char

pagesProjectUrl :: CloudflareConfig -> String
pagesProjectUrl cfg =
  "https://" ++ cfProjectName cfg ++ ".pages.dev/"
