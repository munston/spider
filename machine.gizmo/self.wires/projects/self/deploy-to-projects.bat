@echo off
setlocal
"%~dp0..\..\bin\buttons.exe" "%~dp0deploy-to-projects.buttons"
exit /b %ERRORLEVEL%
