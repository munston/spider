@echo off
rem Fast local connector/site loop. Builds only the three packages consumed by
rem the web installer, then packages and generates public/ without deploying.
setlocal EnableExtensions

set "ROOT=%~dp0"
set "CONNECTOR_BUILD=%ROOT%llambda-site.gizmo\aws-host.wires\projects\aws-host\local-connector\deploy-to-top.bat"
set "MICRON_BUILD=%ROOT%llambda-site.gizmo\llambda-micron.wires\projects\llambda-micron\llambda-micron\deploy-to-top.bat"
set "CLOUDFLARE_BUILD=%ROOT%llambda-site.gizmo\cloudflare.wires\projects\cloudflare\src\cloudflare\deploy-to-top.bat"
set "SITE_PREPARE=%ROOT%llambda-site.gizmo\cloudflare.wires\scripts\deploy-site.bat"

echo [1/4] build local connector
call "%CONNECTOR_BUILD%"
if errorlevel 1 goto failed

echo [2/4] build llambda-micron
call "%MICRON_BUILD%"
if errorlevel 1 goto failed

echo [3/4] build Cloudflare site tool
call "%CLOUDFLARE_BUILD%"
if errorlevel 1 goto failed

echo [4/4] package connector and generate local site
call "%SITE_PREPARE%" --prepare-only
if errorlevel 1 goto failed

echo prepare-web-test: ready at %ROOT%llambda-site.gizmo\cloudflare.wires\public
exit /b 0

:failed
set "STATUS=%ERRORLEVEL%"
echo prepare-web-test: failed with status %STATUS% 1>&2
exit /b %STATUS%
