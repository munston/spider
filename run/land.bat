@echo off
rem Thin shim. The operation itself lives in Elliot; this only locates it.
rem installer.bat and uninstaller.bat stay at the collection root because they
rem must work before Elliot exists, or when a part-way install left it broken.
setlocal EnableExtensions
for %%I in ("%~dp0..") do set "ROOT=%%~fI"
set "ELLIOT=%ROOT%\machine.gizmo\elliot.wires\bin\elliot.exe"
if not exist "%ELLIOT%" (
  echo elliot.exe not found: install first via installer.bat 1>&2
  exit /b 1
)
rem Elliot resolves elliot.config from its working directory.
pushd "%ROOT%\machine.gizmo" || exit /b 1
"%ELLIOT%" land %*
set "RC=%ERRORLEVEL%"
popd
exit /b %RC%
rem drift-class probe 2
