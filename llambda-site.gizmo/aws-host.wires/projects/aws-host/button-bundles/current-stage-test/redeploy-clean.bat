@echo off
setlocal

call "%~dp0..\current-deploy\clean.bat"
if errorlevel 1 exit /b %ERRORLEVEL%

call "%~dp0..\current-deploy\run.bat"
exit /b %ERRORLEVEL%
