@echo off
rem One publication entrance. The collection-level deploy reserves the RWAT
rem version, rebuilds the stamped connector, verifies the installed binary and
rem packages that exact version before deploying the site.
setlocal EnableExtensions
for %%I in ("%~dp0..") do set "ROOT=%%~fI"
call "%ROOT%\deploy-site.bat" %*
exit /b %ERRORLEVEL%
