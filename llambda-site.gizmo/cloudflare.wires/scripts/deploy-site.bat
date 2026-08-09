@echo off
setlocal

set "SCRIPT_DIR=%~dp0"
for %%I in ("%SCRIPT_DIR%..") do set "WIRES_ROOT=%%~fI"
set "CLOUDFLARE_EXE=%WIRES_ROOT%\bin\cloudflare.exe"
set "PACKAGE_SCRIPT=%WIRES_ROOT%\scripts\package-local-connector.bat"

if not exist "%CLOUDFLARE_EXE%" (
  echo missing cloudflare tool: %CLOUDFLARE_EXE%
  echo run the machine.gizmos installer before deploying this site.
  exit /b 1
)

pushd "%WIRES_ROOT%" >nul || exit /b 1

echo [1/4] package local connector MSIX
call "%PACKAGE_SCRIPT%"
if errorlevel 1 goto failed

echo [2/4] check site.proforma
"%CLOUDFLARE_EXE%" --check-proforma .
if errorlevel 1 goto failed

echo [3/4] generate static site
"%CLOUDFLARE_EXE%" --generate-site .
if errorlevel 1 goto failed

if /i "%~1"=="--prepare-only" (
  echo prepared site in %WIRES_ROOT%\public
  popd >nul
  exit /b 0
)

echo [4/4] deploy site
"%CLOUDFLARE_EXE%" --deploy-site .
if errorlevel 1 goto failed

popd >nul
exit /b 0

:failed
set "STATUS=%ERRORLEVEL%"
popd >nul
exit /b %STATUS%
