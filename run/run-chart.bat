@echo off
rem Not an Elliot operation: this runs a demonstration.gizmo binary.
rem Note that demonstration.gizmo is not present in this collection.
setlocal EnableExtensions
for %%I in ("%~dp0..") do set "ROOT=%%~fI"
set "OUT_DIR=%ROOT%\demonstration.gizmo\scan-chart.wires\bin"
set "EXE=%OUT_DIR%\scan-chart.exe"
set "SVG=%OUT_DIR%\scan.svg"
if not exist "%EXE%" (
  echo scan-chart.exe missing: "%EXE%" 1>&2
  exit /b 1
)
pushd "%OUT_DIR%" || exit /b 1
"%EXE%"
set "RC=%ERRORLEVEL%"
popd
if not "%RC%"=="0" (
  echo scan-chart failed 1>&2
  exit /b %RC%
)
if not exist "%SVG%" (
  echo expected SVG not found: "%SVG%" 1>&2
  exit /b 1
)
start "" "%SVG%"
exit /b 0
