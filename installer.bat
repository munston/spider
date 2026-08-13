@echo off
rem WRITE-PROTECTED - do not edit. Governed by write-protected-file-do-not-edit.txt (rule 4).
rem This installer must remain install-only: every onepush call below passes --install-only.
rem Do not add test/document phases here; use Elliot for full onepush when evidence is required.

setlocal EnableExtensions EnableDelayedExpansion

set "GIZMOS=%~dp0"
set "MACHINE=%GIZMOS%machine.gizmo"

set "SELF_INSTALLER=%MACHINE%\self.wires\installer.bat"
set "GIZMO_INSTALLER=%MACHINE%\gizmos-and-gadgets.wires\installer.bat"
set "ELLIOT_INSTALLER=%MACHINE%\elliot.wires\installer.bat"
set "GIZMO_ONEPUSH=%MACHINE%\gizmos-and-gadgets.wires\onepush.bat"
set "ROBOCOP_ONEPUSH=%MACHINE%\robocop.wires\onepush.bat"
set "ELLIOT_ONEPUSH=%MACHINE%\elliot.wires\onepush.bat"
set "ELLIOT_EXE=%MACHINE%\elliot.wires\bin\elliot.exe"
set "BUTTONS_EXE=%MACHINE%\self.wires\bin\buttons.exe"

pushd "%GIZMOS%" >nul
if errorlevel 1 (
  echo unable to enter gizmos root: "%GIZMOS%" 1>&2
  exit /b 1
)

if not exist "%MACHINE%\" (
  echo machine gizmo not found: "%MACHINE%" 1>&2
  goto fail
)

if not exist "%SELF_INSTALLER%" (
  echo wires installer not found: "%SELF_INSTALLER%" 1>&2
  goto fail
)

if not exist "%GIZMO_ONEPUSH%" (
  echo gizmos-and-gadgets launcher not found: "%GIZMO_ONEPUSH%" 1>&2
  goto fail
)

if not exist "%ELLIOT_ONEPUSH%" (
  echo Elliot onepush launcher not found: "%ELLIOT_ONEPUSH%" 1>&2
  goto fail
)

rem Elliot's executable is NOT a precondition. On a cold or damaged tree it does
rem not exist yet, and the bootstrap below is what establishes it. Requiring it
rem here made a cold install impossible.
if not exist "%GIZMO_INSTALLER%" (
  echo gizmos-and-gadgets bootstrap installer not found: "%GIZMO_INSTALLER%" 1>&2
  goto fail
)

if not exist "%ELLIOT_INSTALLER%" (
  echo Elliot bootstrap installer not found: "%ELLIOT_INSTALLER%" 1>&2
  goto fail
)

rem Each layer is established by the layer below before it is used. The bootstrap
rem installers are idempotent: they report "deployed toolsets present" and exit
rem when both toolsets are complete, so a warm tree pays nothing for them. When a
rem toolset is missing they rebuild it from source through raw cabal, which is the
rem only route available before any gadget tooling exists.
rem
rem Once a layer's tools are present, its onepush --install-only performs the
rem fingerprinted, reproducible install. That is the distinction: the bootstrap
rem makes the tools exist, the onepush makes the install verifiable.

echo [1/4] wires bootstrap
call "%SELF_INSTALLER%"
if errorlevel 1 (
  goto fail
)

if not exist "%BUTTONS_EXE%" (
  echo buttons executable not found after wires bootstrap: "%BUTTONS_EXE%" 1>&2
  goto fail
)

echo [2/4] gizmos-and-gadgets bootstrap
call "%GIZMO_INSTALLER%"
if errorlevel 1 (
  goto fail
)

echo [2b/4] gizmos-and-gadgets onepush --install-only
call "%GIZMO_ONEPUSH%" --install-only
if errorlevel 1 (
  goto fail
)

rem robocop provides the Robocop.HsText, Robocop.FileEdit.* and
rem Robocop.ModuleTransfer.* libraries that elliot's own library imports, so the
rem authority carries "junction elliot robocop". Install order must follow
rem junction direction: a provider is established before its consumer. Leaving
rem robocop to the [4/4] sweep put the provider after the consumer and only
rem appeared to work because the dependency is library-only, so cabal pulled
rem robocop's sources into elliot's build plan and repaired the order silently.
call :run_onepush_script "[2c/4]" "machine.gizmo" "robocop" "%ROBOCOP_ONEPUSH%" "%BUTTONS_EXE%"
if errorlevel 1 (
  goto fail
)

echo [3/4] elliot bootstrap
call "%ELLIOT_INSTALLER%"
if errorlevel 1 (
  goto fail
)

if not exist "%ELLIOT_EXE%" (
  echo Elliot executable not found after bootstrap: "%ELLIOT_EXE%" 1>&2
  goto fail
)

call :run_onepush_script "[3b/4]" "machine.gizmo" "elliot" "%ELLIOT_ONEPUSH%" "%BUTTONS_EXE%"
if errorlevel 1 (
  goto fail
)

rem Every remaining gadget in every gizmo, machine included.
rem
rem The three bootstrapped layers above are skipped by name because they have
rem already been established and installed. Everything else is swept, including
rem gadgets in machine.gizmo: skipping that gizmo wholesale meant a gadget
rem registered there was declared, checked and never built by this installer,
rem which is not registration at all.
echo [4/4] remaining gadgets via elliot
for /d %%D in ("%GIZMOS%*") do (
  if /i "%%~xD"==".gizmo" (
    set "GZ=%%~nxD"
    set "GZBASE=%%~nD"
    set "AUTHORITY=%%~fD\!GZBASE!.gadgets"

    if exist "!AUTHORITY!" (
      for /f "usebackq tokens=2" %%G in (`findstr /r /b /c:"gadget " "!AUTHORITY!"`) do (
        set "SKIP=0"
        if /i "!GZ!"=="machine.gizmo" (
          if /i "%%G"=="self" set "SKIP=1"
          if /i "%%G"=="gizmos-and-gadgets" set "SKIP=1"
          if /i "%%G"=="robocop" set "SKIP=1"
          if /i "%%G"=="elliot" set "SKIP=1"
        )

        if "!SKIP!"=="0" (
          call :run_elliot "!AUTHORITY!" "%%G" "!GZ!"

          if errorlevel 1 (
            goto fail
          )
        )
      )
    )
  )
)

for %%I in ("%GIZMOS%.") do (
  echo installed %%~nxI
)

popd >nul
endlocal
exit /b 0

:run_onepush_script
set "RUN_LOG=%TEMP%\llambda-installer-%RANDOM%-%RANDOM%.log"
call "%~4" --install-only --buttons "%~5" >"!RUN_LOG!" 2>&1
set "RUN_RC=!ERRORLEVEL!"

if not "!RUN_RC!"=="0" (
  echo %~1 %~3 onepush --install-only
  type "!RUN_LOG!"
  del /q "!RUN_LOG!" >nul 2>nul
  exit /b !RUN_RC!
)

findstr /c:"wires:cabal:begin" /c:"garrage stage=build" /c:"gofur stage=install" "!RUN_LOG!" >nul
if errorlevel 1 (
  echo skip %~2 gadget %~3: current
) else (
  echo %~1 %~3 onepush --install-only
  type "!RUN_LOG!"
)

del /q "!RUN_LOG!" >nul 2>nul
exit /b 0

:run_elliot
pushd "%MACHINE%" >nul
if errorlevel 1 (
  echo unable to enter machine gizmo: "%MACHINE%" 1>&2
  exit /b 1
)

set "RUN_LOG=%TEMP%\llambda-installer-%RANDOM%-%RANDOM%.log"
"%ELLIOT_EXE%" --authority "%~1" --target "%~2" onepush --install-only >"!RUN_LOG!" 2>&1
set "RUN_RC=!ERRORLEVEL!"

if not "!RUN_RC!"=="0" (
  echo   elliot onepush: %~3 gadget %~2
  type "!RUN_LOG!"
  del /q "!RUN_LOG!" >nul 2>nul
  popd >nul
  exit /b !RUN_RC!
)

findstr /c:"wires:cabal:begin" /c:"garrage stage=build" /c:"gofur stage=install" "!RUN_LOG!" >nul
if errorlevel 1 (
  echo   skip %~3 gadget %~2: current
) else (
  echo   elliot onepush: %~3 gadget %~2
  type "!RUN_LOG!"
)

del /q "!RUN_LOG!" >nul 2>nul
popd >nul
exit /b 0

:fail
set "INSTALL_RC=%ERRORLEVEL%"
if "%INSTALL_RC%"=="0" (
  set "INSTALL_RC=1"
)

echo installer failed with exit code %INSTALL_RC% 1>&2
popd >nul 2>nul
endlocal & exit /b %INSTALL_RC%
