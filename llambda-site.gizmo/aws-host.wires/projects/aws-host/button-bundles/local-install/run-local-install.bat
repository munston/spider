@echo off
setlocal

if "%BUTTONS_EXE%"=="" set "BUTTONS_EXE=%~dp0..\..\..\buttons\bin\buttons.exe"

if not exist "%BUTTONS_EXE%" (
  echo buttons.exe not found: %BUTTONS_EXE%
  exit /b 1
)

"%BUTTONS_EXE%" --clean "%~dp0."
if errorlevel 1 exit /b %ERRORLEVEL%

"%BUTTONS_EXE%" "%~dp0."
exit /b %ERRORLEVEL%
