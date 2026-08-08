@echo off
rem Thin shim. Stopping the connector is a llambda-site concern, not an Elliot
rem one, so it lives in llambda-builds alongside the other site management.
setlocal EnableExtensions
for %%I in ("%~dp0..") do set "ROOT=%%~fI"
set "BUILDS=%ROOT%\llambda-site.gizmo\llambda-builds.wires\bin\llambda-builds.exe"
if not exist "%BUILDS%" (
  echo llambda-builds.exe not found: install first via installer.bat 1>&2
  exit /b 1
)
"%BUILDS%" kill-connector %*
exit /b %ERRORLEVEL%
