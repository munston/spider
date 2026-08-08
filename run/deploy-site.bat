@echo off
rem Thin shim. Generates the site and rsyncs it to GCLOUD_BUCKET. This replaces
rem the per-project ship-site.bat that used cabal run, which ran a binary out of
rem a build directory and is not how binaries run in this collection.
setlocal EnableExtensions
for %%I in ("%~dp0..") do set "ROOT=%%~fI"
set "BUILDS=%ROOT%\llambda-site.gizmo\llambda-builds.wires\bin\llambda-builds.exe"
if not exist "%BUILDS%" (
  echo llambda-builds.exe not found: install first via installer.bat 1>&2
  exit /b 1
)
"%BUILDS%" deploy-site %*
exit /b %ERRORLEVEL%
