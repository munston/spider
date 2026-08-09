@echo off
setlocal
call "%~dp0deploy-site.bat" %*
exit /b %ERRORLEVEL%
