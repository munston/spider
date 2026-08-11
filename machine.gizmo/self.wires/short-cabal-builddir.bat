@echo off
rem Resolve a short, worktree-isolated Cabal build directory for bootstrap code.
rem Usage: call short-cabal-builddir.bat COLLECTION_ROOT WORK_DIR OUTPUT_VAR
setlocal EnableExtensions
for %%I in ("%~f1\..") do set "COLLECTION_PARENT=%%~fI"
for %%I in ("%COLLECTION_PARENT%\..") do set "PARENT_PARENT=%%~fI"
for %%I in ("%PARENT_PARENT%") do set "PARENT_NAME=%%~nxI"
for %%I in ("%~f1") do set "WORKTREE_TOKEN=%%~nxI"
for %%I in ("%~f2") do set "WORK_TOKEN=%%~nxI"
if /i "%PARENT_NAME%"==".pads" (
  for %%I in ("%PARENT_PARENT%\..") do set "BUILD_ANCHOR=%%~fI"
  for %%I in ("%COLLECTION_PARENT%") do set "COLLECTION_TOKEN=%%~nxI"
) else (
  set "BUILD_ANCHOR=%COLLECTION_PARENT%"
  set "COLLECTION_TOKEN=%WORKTREE_TOKEN%"
  set "WORKTREE_TOKEN=main"
)
if defined WIRES_BUILD_ROOT set "BUILD_ANCHOR=%WIRES_BUILD_ROOT%"
if defined WIRES_BUILD_ROOT (
  set "BUILD_DIR=%BUILD_ANCHOR%\%COLLECTION_TOKEN%\%WORKTREE_TOKEN%\%WORK_TOKEN%-bootstrap"
) else (
  set "BUILD_DIR=%BUILD_ANCHOR%\.builds\%COLLECTION_TOKEN%\%WORKTREE_TOKEN%\%WORK_TOKEN%-bootstrap"
)
if not exist "%BUILD_DIR%" mkdir "%BUILD_DIR%"
endlocal & set "%~3=%BUILD_DIR%"
exit /b 0
