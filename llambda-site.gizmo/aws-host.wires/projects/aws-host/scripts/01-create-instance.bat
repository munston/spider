@echo off
setlocal
pushd "%~dp0.."

if "%~1"=="" (
  echo Usage: scripts\01-create-instance.bat ^<server-name^>
  popd
  exit /b 2
)

set "SERVER_NAME=%~1"
set "STATE_DIR=managed\%SERVER_NAME%"
if not exist "%STATE_DIR%" mkdir "%STATE_DIR%"

set "AWS_HOST_NAME=%SERVER_NAME%"
if "%AWS_HOST_ROOT_GB%"=="" set "AWS_HOST_ROOT_GB=30"
if "%AWS_HOST_INSTANCE_TYPE%"=="" set "AWS_HOST_INSTANCE_TYPE=t3.small"

echo Creating instance for %SERVER_NAME%...
call scripts\run-cli.bat create > "%STATE_DIR%\01-create-instance.log" 2>&1
set "STAGE_EXIT=%ERRORLEVEL%"
type "%STATE_DIR%\01-create-instance.log"

copy /y "%APPDATA%\aws-host\current-host.json" "%STATE_DIR%\current-host.json" >nul 2>nul
call scripts\run-cli.bat node-add-current "%SERVER_NAME%" >> "%STATE_DIR%\01-create-instance.log" 2>&1

popd
exit /b %STAGE_EXIT%
