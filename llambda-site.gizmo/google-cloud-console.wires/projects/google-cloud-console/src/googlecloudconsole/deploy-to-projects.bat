@echo off
rem Generated bootstrap deploy: rebuild this package into the projects tier.
rem Driven by the layer below and by raw cabal, so it never depends on the
rem tool it rebuilds. Do not hand edit; regenerate the gadget lifecycle.
setlocal
for %%I in ("%~dp0..\..\..\..\..\..") do set "MACHINE_GIZMOS=%%~fI"
cd /d "%MACHINE_GIZMOS%" || exit /b 1
set "PACKAGE=llambda-site.gizmo\google-cloud-console.wires\projects\google-cloud-console\src\googlecloudconsole"
if exist "%PACKAGE%\bin" rmdir /s /q "%PACKAGE%\bin"
pushd "%PACKAGE%" || exit /b 1
cabal install all:exes --project-file=cabal.project --installdir=bin --install-method=copy --overwrite-policy=always
set "RC=%ERRORLEVEL%"
popd
if not "%RC%"=="0" exit /b %RC%
if not exist "llambda-site.gizmo\google-cloud-console.wires\projects\bin" mkdir "llambda-site.gizmo\google-cloud-console.wires\projects\bin"
copy /Y "%PACKAGE%\bin\googlecloudconsole.exe" "llambda-site.gizmo\google-cloud-console.wires\projects\bin\googlecloudconsole.exe" >nul
exit /b %ERRORLEVEL%
