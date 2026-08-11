@echo off
setlocal EnableExtensions EnableDelayedExpansion
for %%I in ("%~dp0.") do set "ROOT=%%~fI"
set "TOP=%ROOT%\bin"
set "PROJECTS=%ROOT%\projects\bin"
set "SELF=%ROOT%\projects\self"
set "SEED=%SELF%\codfish"
set "REBUILD=0"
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
call :complete "%TOP%"
set "TOP_OK=!ERRORLEVEL!"
call :complete "%PROJECTS%"
set "PROJECTS_OK=!ERRORLEVEL!"
if "!REBUILD!"=="0" if "!TOP_OK!"=="0" if "!PROJECTS_OK!"=="0" (
  echo skip self bootstrap: deployed toolsets present
  goto manifests
)
echo [bootstrap] deploy self tools
if "!TOP_OK!"=="1" if "!PROJECTS_OK!"=="1" goto seed
if "!TOP_OK!"=="0" if "!PROJECTS_OK!"=="1" (
  call "%SELF%\deploy-to-projects.bat"
  if errorlevel 1 exit /b !ERRORLEVEL!
  goto verify
)
if "!TOP_OK!"=="1" if "!PROJECTS_OK!"=="0" (
  call "%SELF%\deploy-to-top.bat"
  if errorlevel 1 exit /b !ERRORLEVEL!
  goto verify
)
call "%SELF%\deploy-to-top.bat"
if errorlevel 1 exit /b !ERRORLEVEL!
call "%SELF%\deploy-to-projects.bat"
if errorlevel 1 exit /b !ERRORLEVEL!
goto verify
:seed
if not exist "%TOP%" mkdir "%TOP%"
if not exist "%PROJECTS%" mkdir "%PROJECTS%"
pushd "%SEED%"
call "%ROOT%\short-cabal-builddir.bat" "%ROOT%\..\.." "%SEED%" CABAL_BUILD_DIR
if errorlevel 1 exit /b !ERRORLEVEL!
echo [bootstrap] cabal build directory: !CABAL_BUILD_DIR!
cabal install all:exes --project-file=cabal.project --builddir="!CABAL_BUILD_DIR!" --install-method=copy --installdir="%TOP%" --overwrite-policy=always
set "RC=!ERRORLEVEL!"
popd
if not "!RC!"=="0" exit /b !RC!
for %%E in (buttons garrage gofur wires codfish) do (
  if not exist "%TOP%\%%E.exe" (
    echo initial bootstrap missing %%E.exe 1>&2
    exit /b 1
  )
  copy /y "%TOP%\%%E.exe" "%PROJECTS%\%%E.exe" >nul
  if errorlevel 1 exit /b !ERRORLEVEL!
)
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
:manifests
if not exist "%ROOT%\.build" mkdir "%ROOT%\.build"
if not exist "%ROOT%\.install" mkdir "%ROOT%\.install"
if not exist "%ROOT%\.test" mkdir "%ROOT%\.test"
if not exist "%ROOT%\.document" mkdir "%ROOT%\.document"
if not exist "%ROOT%\.build\build.buttons" type nul > "%ROOT%\.build\build.buttons"
if not exist "%ROOT%\.install\install.buttons" type nul > "%ROOT%\.install\install.buttons"
if not exist "%ROOT%\.test\test.buttons" type nul > "%ROOT%\.test\test.buttons"
if not exist "%ROOT%\.document\document.buttons" type nul > "%ROOT%\.document\document.buttons"
call "%TOP%\wires.exe" --shielding-contract >nul
exit /b !ERRORLEVEL!
:complete
for %%E in (buttons garrage gofur wires codfish) do (
  if not exist "%~1\%%E.exe" exit /b 1
)
exit /b 0
