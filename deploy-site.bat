@echo off
setlocal EnableExtensions EnableDelayedExpansion

set "ROOT=%~dp0"
set "CLOUDFLARE_ROOT=%ROOT%llambda-site.gizmo\cloudflare.wires"
set "CLOUDFLARE_EXE=%CLOUDFLARE_ROOT%\bin\cloudflare.exe"
set "PACKAGE_SCRIPT=%CLOUDFLARE_ROOT%\scripts\package-local-connector.bat"
set "VERSION_EXE=%ROOT%machine.gizmo\self.wires\bin\rwat-version.exe"
set "VERSION_CONFIG=%ROOT%versions.config"
set "CONNECTOR_CABAL=%ROOT%llambda-site.gizmo\aws-host.wires\projects\aws-host\local-connector\local-connector.cabal"
set "CONNECTOR_EXE=%ROOT%llambda-site.gizmo\aws-host.wires\bin\llambda-local-connector.exe"
set "CONNECTOR_BUILD=%ROOT%llambda-site.gizmo\aws-host.wires\projects\aws-host\local-connector\deploy-to-top.bat"
set "MICRON_BUILD=%ROOT%llambda-site.gizmo\llambda-micron.wires\projects\llambda-micron\llambda-micron\deploy-to-top.bat"
set "CLOUDFLARE_BUILD=%ROOT%llambda-site.gizmo\cloudflare.wires\projects\cloudflare\src\cloudflare\deploy-to-top.bat"
set "VERSION_OUT=%TEMP%\llambda-release-version-%RANDOM%.txt"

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

if not exist "%VERSION_EXE%" (
  echo deploy-site: RWAT version publisher not found: 1>&2
  echo   %VERSION_EXE% 1>&2
  echo Run installer.bat once to establish the publication tools. 1>&2
  exit /b 1
)

echo [1/8] reserve connector release version
"%VERSION_EXE%" bump-and-stamp "%VERSION_CONFIG%" llambda-connector "%CONNECTOR_CABAL%" > "%VERSION_OUT%"
if errorlevel 1 goto failed_before_pushd
set /p RELEASE_VERSION=<"%VERSION_OUT%"
del /q "%VERSION_OUT%" >nul 2>nul
if not defined RELEASE_VERSION (
  echo deploy-site: RWAT returned no release version 1>&2
  exit /b 1
)
echo connector release %RELEASE_VERSION%

echo [2/8] rebuild the three publication packages
rem A site release consumes exactly these executables. The collection installer
rem walks every gadget in every gizmo; doing that here made an incremental web
rem test pay for dozens of unrelated freshness checks and builds. Each generated
rem deploy script uses Cabal's shared incremental store, so dependencies are
rem still rebuilt when their sources actually changed.
call "%CONNECTOR_BUILD%"
if errorlevel 1 goto failed_before_pushd
call "%MICRON_BUILD%"
if errorlevel 1 goto failed_before_pushd
call "%CLOUDFLARE_BUILD%"
if errorlevel 1 goto failed_before_pushd

set "INSTALLED_VERSION="
"%CONNECTOR_EXE%" version > "%VERSION_OUT%"
if errorlevel 1 goto failed_before_pushd
set /p INSTALLED_VERSION=<"%VERSION_OUT%"
del /q "%VERSION_OUT%" >nul 2>nul
if not "!INSTALLED_VERSION!"=="!RELEASE_VERSION!" (
  echo deploy-site: installed connector is stale: expected !RELEASE_VERSION! got !INSTALLED_VERSION! 1>&2
  exit /b 1
)
echo installed connector version verified: %RELEASE_VERSION%

pushd "%CLOUDFLARE_ROOT%" >nul || exit /b 1

echo [3/8] check Cloudflare access
"%CLOUDFLARE_EXE%" --check
if errorlevel 1 goto failed

echo [4/8] package signed local connector
call "%PACKAGE_SCRIPT%"
if errorlevel 1 goto failed

echo [5/8] validate generated-site inputs
"%CLOUDFLARE_EXE%" --check-proforma
if errorlevel 1 goto failed
"%CLOUDFLARE_EXE%" --self-test
if errorlevel 1 goto failed

echo [6/8] deploy compiled site
"%CLOUDFLARE_EXE%" --deploy-site .
if errorlevel 1 goto failed

echo [7/8] verify production site and installer
"%CLOUDFLARE_EXE%" --verify-site
if errorlevel 1 goto failed

curl.exe --fail --silent --show-error --retry 6 --retry-delay 2 --retry-all-errors --head "https://llambda.net/install/llambda-local-connector.msix" >nul
if errorlevel 1 goto failed

echo [8/8] report published connector version
echo llambda connector %RELEASE_VERSION%

popd >nul
echo deploy-site: production deployment verified
exit /b 0

:failed
set "STATUS=%ERRORLEVEL%"
popd >nul
echo deploy-site: failed with status %STATUS% 1>&2
exit /b %STATUS%

:failed_before_pushd
set "STATUS=%ERRORLEVEL%"
if exist "%VERSION_OUT%" del /q "%VERSION_OUT%" >nul 2>nul
echo deploy-site: failed with status %STATUS% 1>&2
exit /b %STATUS%
