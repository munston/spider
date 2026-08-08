@echo off
setlocal

if "%~1"=="" (
  echo Usage: deploy-source-ghcup.bat ^<instance-id^>
  exit /b 2
)

set "INSTANCE_ID=%~1"
set "LOG_FILE=deploy-source-ghcup.log"

echo Deploying source to %INSTANCE_ID% with remote GHCup/Cabal...
echo Log: %CD%\%LOG_FILE%

bin\aws-host-cli.exe deploy-source "%INSTANCE_ID%" > "%LOG_FILE%" 2>&1
set "DEPLOY_EXIT=%ERRORLEVEL%"

type "%LOG_FILE%"
exit /b %DEPLOY_EXIT%
