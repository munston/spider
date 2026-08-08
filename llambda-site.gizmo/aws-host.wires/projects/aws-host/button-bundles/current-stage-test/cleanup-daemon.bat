@echo off
setlocal

call "%~dp0..\current-cleanup\clean.bat"
if errorlevel 1 exit /b %ERRORLEVEL%

call "%~dp0..\current-cleanup\run.bat"
exit /b %ERRORLEVEL%
