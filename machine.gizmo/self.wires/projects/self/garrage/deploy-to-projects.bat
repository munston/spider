@echo off
setlocal
for %%I in ("%~dp0..\..\..\..\..") do set "MACHINE_GIZMOS=%%~fI"
cd /d "%MACHINE_GIZMOS%" || exit /b 1
set "PACKAGE=machine.gizmo\self.wires\projects\self\garrage"
if exist "%PACKAGE%\bin" rmdir /s /q "%PACKAGE%\bin"
pushd "%PACKAGE%" || exit /b 1
cabal install all:exes --project-file=cabal.project --installdir=bin --install-method=copy --overwrite-policy=always
set "RC=%ERRORLEVEL%"
popd
if not "%RC%"=="0" exit /b %RC%
if not exist "machine.gizmo\self.wires\projects\bin" mkdir "machine.gizmo\self.wires\projects\bin"
copy /Y "%PACKAGE%\bin\garrage.exe" "machine.gizmo\self.wires\projects\bin\garrage.exe" >nul
exit /b %ERRORLEVEL%
