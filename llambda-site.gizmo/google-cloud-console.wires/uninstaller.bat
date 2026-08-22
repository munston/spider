@echo off
setlocal EnableExtensions
set "ROOT=%~dp0."
set "RUNTIME_EXE=%ROOT%\..\..\machine.gizmo\gizmos-and-gadgets.wires\bin\gizmo-runtime.exe"
set "GADGETS_FILE=%ROOT%\..\llambda-site.gadgets"
if not "%~1"=="" (
  echo uninstaller accepts no arguments
  exit /b 2
)
if not exist "%RUNTIME_EXE%" (
  echo gizmo runtime not found: %RUNTIME_EXE%
  exit /b 1
)
"%RUNTIME_EXE%" clean "%GADGETS_FILE%" "google-cloud-console"
exit /b %ERRORLEVEL%
