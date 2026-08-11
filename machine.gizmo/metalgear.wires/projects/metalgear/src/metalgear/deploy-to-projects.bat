@echo off
rem Generated bootstrap deploy: rebuild this package into the projects tier.
rem Driven by the layer below and by raw cabal, so it never depends on the
rem tool it rebuilds. Do not hand edit; regenerate the gadget lifecycle.
setlocal
for %%I in ("%~dp0..\..\..\..\..\..") do set "MACHINE_GIZMOS=%%~fI"
cd /d "%MACHINE_GIZMOS%" || exit /b 1
set "PACKAGE=machine.gizmo\metalgear.wires\projects\metalgear\src\metalgear"
if exist "%PACKAGE%\bin" rmdir /s /q "%PACKAGE%\bin"
pushd "%PACKAGE%" || exit /b 1
call "%MACHINE_GIZMOS%\machine.gizmo\self.wires\short-cabal-builddir.bat" "%MACHINE_GIZMOS%" "%MACHINE_GIZMOS%\%PACKAGE%" CABAL_BUILD_DIR
if errorlevel 1 exit /b %ERRORLEVEL%
echo [bootstrap] cabal build directory: %CABAL_BUILD_DIR%
cabal install all:exes --project-file=cabal.project --builddir="%CABAL_BUILD_DIR%" --installdir=bin --install-method=copy --overwrite-policy=always
set "RC=%ERRORLEVEL%"
popd
if not "%RC%"=="0" exit /b %RC%
if not exist "machine.gizmo\metalgear.wires\projects\bin" mkdir "machine.gizmo\metalgear.wires\projects\bin"
copy /Y "%PACKAGE%\bin\metalgear.exe" "machine.gizmo\metalgear.wires\projects\bin\metalgear.exe" >nul
exit /b %ERRORLEVEL%
