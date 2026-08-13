@echo off
setlocal EnableExtensions EnableDelayedExpansion
set "ROOT=%~dp0."
set "RUNTIME_EXE=C:\GIZMOS\llambda.gizmos\machine.gizmo\gizmos-and-gadgets.wires\bin\gizmo-runtime.exe"
set "GADGETS_FILE=C:\GIZMOS\llambda.gizmos\machine.gizmo\machine.gadgets"
set "GADGET_NAME=gizmos-and-gadgets"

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
if not exist "%ROOT%\.build\build.buttons" goto regenerate_lifecycle
if not exist "%ROOT%\.install\install.buttons" goto regenerate_lifecycle
goto lifecycle_ready

:regenerate_lifecycle
"%RUNTIME_EXE%" refresh-gadget-lifecycle "%GADGETS_FILE%" "%GADGET_NAME%"
if errorlevel 1 exit /b !ERRORLEVEL!

:lifecycle_ready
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
