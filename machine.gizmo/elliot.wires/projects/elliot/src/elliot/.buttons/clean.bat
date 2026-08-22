@echo off
setlocal
"%~dp0..\..\..\..\..\bin\buttons.exe" --clean "%~dp0make.buttons"
exit /b %ERRORLEVEL%
