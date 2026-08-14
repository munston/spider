@echo off
rem Bootstrap installer for the gizmos-and-gadgets gadget.
rem
rem Mirrors machine.gizmo\self.wires\installer.bat. Two complete toolsets are
rem kept: TOP (bin) and PROJECTS (projects\bin). Either can be rebuilt from the
rem other, so losing one is always recoverable. The deploy scripts are driven by
rem self's buttons.exe -- the layer below -- and build through raw cabal, so
rem nothing here depends on gizmo-runtime, operations-hs or merlin existing.
rem That is what makes this a bootstrap rather than an onepush.
setlocal EnableExtensions EnableDelayedExpansion
for %%I in ("%~dp0.") do set "ROOT=%%~fI"
set "TOP=%ROOT%\bin"
set "PROJECTS=%ROOT%\projects\bin"
set "MANIFESTS=%ROOT%\projects"
for %%I in ("%ROOT%\..\self.wires\bin\buttons.exe") do set "BUTTONS=%%~fI"
for %%I in ("%ROOT%\..\..") do set "COLLECTION=%%~fI"
set "SUPERVISOR=%TOP%\operations-hs.exe"
set "REBUILD=0"
set "BOOTSTRAP_SKIPPED=0"

:parse
if "%~1"=="" goto parsed
if /i "%~1"=="--rebuild-bootstrap" (
  set "REBUILD=1"
  shift
  goto parse
)
echo unsupported option: %~1 1>&2
exit /b 1

:parsed
if not exist "%BUTTONS%" (
  echo self bootstrap incomplete; buttons.exe not found: %BUTTONS% 1>&2
  echo run machine.gizmo\self.wires\installer.bat first 1>&2
  exit /b 1
)

call :complete "%TOP%"
set "TOP_OK=!ERRORLEVEL!"
call :complete "%PROJECTS%"
set "PROJECTS_OK=!ERRORLEVEL!"

if "!REBUILD!"=="0" if "!TOP_OK!"=="0" if "!PROJECTS_OK!"=="0" (
  set "BOOTSTRAP_SKIPPED=1"
  goto quiesce
)

echo [bootstrap] deploy gizmos-and-gadgets tools
if "!TOP_OK!"=="0" if "!PROJECTS_OK!"=="1" (
  call :deploy projects
  if errorlevel 1 exit /b !ERRORLEVEL!
  goto verify
)
if "!TOP_OK!"=="1" if "!PROJECTS_OK!"=="0" (
  call :deploy top
  if errorlevel 1 exit /b !ERRORLEVEL!
  goto verify
)
call :deploy top
if errorlevel 1 exit /b !ERRORLEVEL!
call :deploy projects
if errorlevel 1 exit /b !ERRORLEVEL!

:verify
call :complete "%TOP%"
if errorlevel 1 (
  echo top-level bootstrap deployment incomplete 1>&2
  exit /b 1
)
call :complete "%PROJECTS%"
if errorlevel 1 (
  echo projects-level bootstrap deployment incomplete 1>&2
  exit /b 1
)
:quiesce
if not exist "%SUPERVISOR%" (
  echo queue supervisor not found after bootstrap: %SUPERVISOR% 1>&2
  exit /b 1
)
pushd "%COLLECTION%" >nul
if errorlevel 1 (
  echo unable to enter collection for queue supervision: %COLLECTION% 1>&2
  exit /b 1
)
"%SUPERVISOR%" queue-quiesce
set "QUIESCE_CODE=!ERRORLEVEL!"
popd
if not "!QUIESCE_CODE!"=="0" exit /b !QUIESCE_CODE!
if "!BOOTSTRAP_SKIPPED!"=="1" (
  echo skip gizmos-and-gadgets bootstrap: deployed toolsets present; queue exhausted
) else (
  echo gizmos-and-gadgets bootstrap complete; queue exhausted
)
exit /b 0

:deploy
"%BUTTONS%" "%MANIFESTS%\deploy-to-%~1.buttons"
exit /b %ERRORLEVEL%

:complete
for %%E in (gizmo-runtime operations-hs merlin) do (
  if not exist "%~1\%%E.exe" exit /b 1
)
exit /b 0
