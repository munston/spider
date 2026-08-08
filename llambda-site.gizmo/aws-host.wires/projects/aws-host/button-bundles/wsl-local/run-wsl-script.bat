@echo off
setlocal

if "%~1"=="" (
  echo usage: run-wsl-script.bat path\to\script.sh
  exit /b 2
)

where wsl.exe >nul 2>nul
if errorlevel 1 (
  echo wsl.exe not found
  exit /b 1
)

for /f "usebackq delims=" %%P in (`wsl.exe wslpath -a "%~f1"`) do set "WSL_SCRIPT=%%P"
if "%WSL_SCRIPT%"=="" (
  echo unable to translate script path for WSL: %~f1
  exit /b 1
)

wsl.exe bash "%WSL_SCRIPT%"
exit /b %ERRORLEVEL%
