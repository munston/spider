@echo off
rem Thin shim. Site shipping is deliberately not an Elliot operation: Elliot is
rem the machine layer and must not know a product. llambda-builds owns the site
rem knowledge and passes it into Elliot's shipping mechanism.
setlocal EnableExtensions
for %%I in ("%~dp0..") do set "ROOT=%%~fI"
set "BUILDS=%ROOT%\llambda-site.gizmo\llambda-builds.wires\bin\llambda-builds.exe"
if not exist "%BUILDS%" (
  echo llambda-builds.exe not found: install first via installer.bat 1>&2
  exit /b 1
)
"%BUILDS%" ship-site %*
exit /b %ERRORLEVEL%
