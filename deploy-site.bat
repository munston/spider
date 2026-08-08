@echo off
setlocal EnableExtensions

set "ROOT=%~dp0"
set "CLOUDFLARE_ROOT=%ROOT%llambda-site.gizmo\cloudflare.wires"
set "CLOUDFLARE_EXE=%CLOUDFLARE_ROOT%\bin\cloudflare.exe"
set "PACKAGE_SCRIPT=%CLOUDFLARE_ROOT%\scripts\package-local-connector.bat"

if not exist "%CLOUDFLARE_EXE%" (
  echo deploy-site: installed Cloudflare tool not found: 1>&2
  echo   %CLOUDFLARE_EXE% 1>&2
  echo Run installer.bat successfully before deploy-site.bat. 1>&2
  exit /b 1
)

if not exist "%CLOUDFLARE_ROOT%\API_key.txt" (
  echo deploy-site: Cloudflare credential not found: 1>&2
  echo   %CLOUDFLARE_ROOT%\API_key.txt 1>&2
  exit /b 1
)

pushd "%CLOUDFLARE_ROOT%" >nul || exit /b 1

echo [1/5] check Cloudflare access
"%CLOUDFLARE_EXE%" --check
if errorlevel 1 goto failed

echo [2/5] package signed local connector
call "%PACKAGE_SCRIPT%"
if errorlevel 1 goto failed

echo [3/5] validate generated-site inputs
"%CLOUDFLARE_EXE%" --check-proforma
if errorlevel 1 goto failed
"%CLOUDFLARE_EXE%" --self-test
if errorlevel 1 goto failed

echo [4/5] deploy compiled site
"%CLOUDFLARE_EXE%" --deploy-site .
if errorlevel 1 goto failed

echo [5/5] verify production site and installer
"%CLOUDFLARE_EXE%" --verify-site
if errorlevel 1 goto failed
curl.exe --fail --silent --show-error --retry 6 --retry-delay 2 --retry-all-errors --head "https://llambda.net/install/llambda-local-connector.msix" >nul
if errorlevel 1 goto failed

popd >nul
echo deploy-site: production deployment verified
exit /b 0

:failed
set "STATUS=%ERRORLEVEL%"
popd >nul
echo deploy-site: failed with status %STATUS% 1>&2
exit /b %STATUS%
