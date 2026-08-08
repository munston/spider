@echo off
setlocal

set "PID_FILE=setup-remote-haskell-ghcup.pid"

if not exist "%PID_FILE%" (
  echo No PID file found: %CD%\%PID_FILE%
  exit /b 1
)

set /p TARGET_PID=<"%PID_FILE%"

if "%TARGET_PID%"=="" (
  echo PID file is empty: %CD%\%PID_FILE%
  exit /b 1
)

echo Stopping aws-host-cli process tree for PID %TARGET_PID%...
taskkill /PID %TARGET_PID% /T /F
set "KILL_EXIT=%ERRORLEVEL%"

if "%KILL_EXIT%"=="0" (
  del /q "%PID_FILE%" 2>nul
)

exit /b %KILL_EXIT%
