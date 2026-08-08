@echo off
setlocal
pushd "%~dp0.."

if "%~1"=="" (
  echo Usage: scripts\04-verify-server.bat ^<server-name^>
  popd
  exit /b 2
)

set "SERVER_NAME=%~1"
set "STATE_DIR=managed\%SERVER_NAME%"
if not exist "%STATE_DIR%" mkdir "%STATE_DIR%"

call scripts\run-cli.bat node-ping "%SERVER_NAME%" > "%STATE_DIR%\04-verify-server.log" 2>&1
set "STAGE_EXIT=%ERRORLEVEL%"
type "%STATE_DIR%\04-verify-server.log"
popd
exit /b %STAGE_EXIT%
