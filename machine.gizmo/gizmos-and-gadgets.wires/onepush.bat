@echo off
setlocal
set "ROOT=%~dp0."
set "AUTH=%ROOT%\..\machine.gadgets"
set "RUNTIME=%ROOT%\bin\gizmo-runtime.exe"
set "WIRES=%ROOT%\..\self.wires\bin\wires.exe"
set "GADGET=gizmos-and-gadgets"
set "PROJECTS=%ROOT%\projects"
set "INSTALL_ONLY=0"

:parse_args
if "%~1"=="" goto args_done
if "%~1"=="--install-only" (
    set "INSTALL_ONLY=1"
    shift
    goto parse_args
)
if "%~1"=="--buttons" (
    shift
    shift
    goto parse_args
)
if not "%~1"=="" (
    echo unsupported option: %~1
    echo allowed options are --install-only and --buttons ^<path^>
    exit /b 1
)
goto args_done

:args_done
if not exist "%ROOT%\bin" mkdir "%ROOT%\bin"

call :all_host_tools_fresh
if not errorlevel 1 (
    echo skip gizmos-and-gadgets host tools: install freshness ok
    goto host_tools_ready
)

echo building gizmos-and-gadgets host tools: stale or missing
if not exist "%WIRES%" (
    echo wires.exe not found: %WIRES%
    exit /b 1
)
"%WIRES%" cabal-exec build-exe "%PROJECTS%" --copy operations-hs "%ROOT%\bin" --copy merlin "%ROOT%\bin" --copy gizmo-runtime "%ROOT%\bin"
if errorlevel 1 exit /b %ERRORLEVEL%

:host_tools_ready
if "%INSTALL_ONLY%"=="1" exit /b 0

echo running operations-hs-contract
if not exist "%WIRES%" (
    echo wires.exe not found: %WIRES%
    exit /b 1
)
"%WIRES%" cabal-exec build-only "%PROJECTS%" -- test operations-hs-contract --project-file=cabal.project --builddir=C:\wb2
exit /b %ERRORLEVEL%

:all_host_tools_fresh
if not exist "%RUNTIME%" exit /b 1
"%RUNTIME%" bin-fresh "%AUTH%" %GADGET% operations-hs >nul 2>&1
if errorlevel 1 exit /b 1
"%RUNTIME%" bin-fresh "%AUTH%" %GADGET% merlin >nul 2>&1
if errorlevel 1 exit /b 1
"%RUNTIME%" bin-fresh "%AUTH%" %GADGET% gizmo-runtime >nul 2>&1
if errorlevel 1 exit /b 1
exit /b 0