@echo off
setlocal

set "CLI=bin\aws-host-cli.exe"
if exist "%CLI%" goto run_cli

for /f "delims=" %%F in ('powershell -NoProfile -Command "Get-ChildItem -Path dist-newstyle\build -Recurse -Filter aws-host-cli.exe | Sort-Object LastWriteTime -Descending | Select-Object -First 1 -ExpandProperty FullName"') do set "CLI=%%F"

:run_cli
if not exist "%CLI%" (
  echo aws-host-cli.exe not found. Run install.bat or cabal v2-build exe:aws-host-cli first.
  exit /b 1
)

"%CLI%" %*
