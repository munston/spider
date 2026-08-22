@echo off
setlocal EnableExtensions EnableDelayedExpansion
set "ROOT=%~dp0."
set "RUNTIME_EXE=%ROOT%\..\..\machine.gizmo\gizmos-and-gadgets.wires\bin\gizmo-runtime.exe"
set "GADGETS_FILE=%ROOT%\..\llambda-site.gadgets"
set "GADGET_NAME=google-cloud-console"

set "INSTALL_ONLY=0"
set "BUTTONS_EXE="

:parse_args
if "%~1"=="" goto args_done
if "%~1"=="--install-only" (
    set "INSTALL_ONLY=1"
    shift
    goto parse_args
)
if "%~1"=="--buttons" (
  if "%~2"=="" (
    echo missing value for --buttons
    exit /b 1
  )
  set "BUTTONS_EXE=%~2"
  shift
  shift
  goto parse_args
)
echo unsupported option: %~1
echo allowed options are --install-only and --buttons ^<path^>
exit /b 1

:args_done
rem Refresh validates existing aggregates as well as creating missing ones.
"%RUNTIME_EXE%" refresh-gadget-lifecycle "%GADGETS_FILE%" "%GADGET_NAME%"
if errorlevel 1 exit /b !ERRORLEVEL!

if "%BUTTONS_EXE%"=="" (
  set "RESOLVE_FILE=%TEMP%\gizmo-buttons-%RANDOM%.txt"
  "%RUNTIME_EXE%" resolve-program-path "%GADGETS_FILE%" "%GADGET_NAME%" buttons > "!RESOLVE_FILE!"
  if errorlevel 1 exit /b !ERRORLEVEL!
  set /p BUTTONS_EXE=<"!RESOLVE_FILE!"
  del "!RESOLVE_FILE!" >nul 2>nul
)
if not exist "%BUTTONS_EXE%" (
  echo buttons executable not found: %BUTTONS_EXE%
  exit /b 1
)

"%BUTTONS_EXE%" "%ROOT%\.build\build.buttons"
if errorlevel 1 exit /b %ERRORLEVEL%

"%BUTTONS_EXE%" "%ROOT%\.install\install.buttons"
if errorlevel 1 exit /b %ERRORLEVEL%

if "%INSTALL_ONLY%"=="1" exit /b 0

"%BUTTONS_EXE%" "%ROOT%\.test\test.buttons"
if errorlevel 1 exit /b %ERRORLEVEL%

exit /b %ERRORLEVEL%
