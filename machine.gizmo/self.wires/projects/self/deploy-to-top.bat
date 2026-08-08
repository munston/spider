@echo off
setlocal
"%~dp0..\bin\buttons.exe" "%~dp0deploy-to-top.buttons"
exit /b %ERRORLEVEL%
