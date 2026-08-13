@echo off
rem Generated bootstrap deploy: rebuild this package into the top tier.
rem Driven by the layer below and by raw cabal, so it never depends on the
rem tool it rebuilds. Do not hand edit; regenerate the gadget lifecycle.
setlocal
for %%I in ("%~dp0..\..\..\..\..\..") do set "MACHINE_GIZMOS=%%~fI"
cd /d "%MACHINE_GIZMOS%" || exit /b 1
set "PACKAGE=machine.gizmo\spock.wires\projects\spock\src\spock"
if exist "%PACKAGE%\bin" rmdir /s /q "%PACKAGE%\bin"
pushd "%PACKAGE%" || exit /b 1
cabal install all:exes --project-file=cabal.project --installdir=bin --install-method=copy --overwrite-policy=always
set "RC=%ERRORLEVEL%"
popd
if not "%RC%"=="0" exit /b %RC%
if not exist "machine.gizmo\spock.wires\bin" mkdir "machine.gizmo\spock.wires\bin"
copy /Y "%PACKAGE%\bin\spock.exe" "machine.gizmo\spock.wires\bin\spock.exe" >nul
exit /b %ERRORLEVEL%
