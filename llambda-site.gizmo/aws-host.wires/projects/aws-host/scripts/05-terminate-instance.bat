@echo off
setlocal
pushd "%~dp0.."

if "%~1"=="" (
  echo Usage: scripts\05-terminate-instance.bat ^<server-name^>
  popd
  exit /b 2
)

set "SERVER_NAME=%~1"
set "STATE_DIR=managed\%SERVER_NAME%"
if not exist "%STATE_DIR%" mkdir "%STATE_DIR%"

for /f "tokens=2 delims=:," %%I in ('findstr /C:"\"instanceId\"" "%STATE_DIR%\current-host.json"') do set "INSTANCE_ID=%%~I"
set "INSTANCE_ID=%INSTANCE_ID:"=%"
set "INSTANCE_ID=%INSTANCE_ID: =%"

if "%INSTANCE_ID%"=="" (
  echo Could not find instanceId in %STATE_DIR%\current-host.json
  popd
  exit /b 1
)

call scripts\run-cli.bat terminate "%INSTANCE_ID%" > "%STATE_DIR%\05-terminate-instance.log" 2>&1
set "STAGE_EXIT=%ERRORLEVEL%"
type "%STATE_DIR%\05-terminate-instance.log"
popd
exit /b %STAGE_EXIT%
