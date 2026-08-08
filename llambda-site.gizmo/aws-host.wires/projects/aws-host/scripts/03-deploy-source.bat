@echo off
setlocal
pushd "%~dp0.."

if "%~1"=="" (
  echo Usage: scripts\03-deploy-source.bat ^<server-name^>
  popd
  exit /b 2
)

set "SERVER_NAME=%~1"
set "STATE_DIR=managed\%SERVER_NAME%"
if not exist "%STATE_DIR%" mkdir "%STATE_DIR%"

echo Deploying full source directory for %SERVER_NAME%...
call scripts\run-cli.bat deploy-source > "%STATE_DIR%\03-deploy-source.log" 2>&1
set "STAGE_EXIT=%ERRORLEVEL%"
type "%STATE_DIR%\03-deploy-source.log"

if "%STAGE_EXIT%"=="0" call scripts\run-cli.bat server-add "%SERVER_NAME%-proof-daemon" "%SERVER_NAME%" 4000 daemon-transport-verification >> "%STATE_DIR%\03-deploy-source.log" 2>&1

popd
exit /b %STAGE_EXIT%
