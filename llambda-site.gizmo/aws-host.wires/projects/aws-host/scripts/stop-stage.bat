@echo off
setlocal
pushd "%~dp0.."

if "%~1"=="" (
  echo Usage: scripts\stop-stage.bat ^<server-name^> [pid-file-name]
  popd
  exit /b 2
)

set "SERVER_NAME=%~1"
set "PID_NAME=%~2"
if "%PID_NAME%"=="" set "PID_NAME=02-setup-remote-haskell.pid"
set "PID_FILE=managed\%SERVER_NAME%\%PID_NAME%"

if not exist "%PID_FILE%" (
  echo No PID file found: %PID_FILE%
  popd
  exit /b 1
)

set /p TARGET_PID=<"%PID_FILE%"
taskkill /PID %TARGET_PID% /T /F
set "KILL_EXIT=%ERRORLEVEL%"
popd
exit /b %KILL_EXIT%
