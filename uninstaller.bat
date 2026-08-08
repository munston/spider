@echo off
setlocal EnableExtensions EnableDelayedExpansion

for %%I in ("%~dp0.") do set "GIZMOS=%%~fI"
set "MACHINE=%GIZMOS%\machine.gizmo\"
set "ELLIOT=%MACHINE%elliot.wires\bin\elliot.exe"
set "RUNTIME=%MACHINE%gizmos-and-gadgets.wires\bin\gizmo-runtime.exe"

if not exist "%RUNTIME%" (
  echo ERROR: gizmo runtime not found:
  echo   %RUNTIME%
  exit /b 1
)

if not exist "%ELLIOT%" (
  echo ERROR: Elliot executable not found:
  echo   %ELLIOT%
  exit /b 1
)

echo uninstalling additional gizmos via elliot
for /d %%D in ("%GIZMOS%\*") do (
  set "GZ=%%~nxD"
  if /i not "!GZ!"=="machine.gizmo" if /i not "!GZ!"=="inbox" if /i not "!GZ:~-5!"=="-prev" (
    set "GZBASE=%%~nD"
    if exist "%%D\!GZBASE!.gadgets" (
      for /f "usebackq tokens=2" %%G in (`findstr /r /b /c:"gadget " "%%D\!GZBASE!.gadgets"`) do (
        call :uninstall_if_present "%%D\!GZBASE!.gadgets" %%G "!GZBASE!.gizmo gadget %%G"
        if errorlevel 1 exit /b !ERRORLEVEL!
      )
    )
  )
)

echo uninstalling machine.gizmo via elliot
rem Every remaining gadget declared in machine.gadgets, mirroring installer.bat's
rem [4/4] sweep. Hardcoding self/elliot/gizmos-and-gadgets here meant a gadget
rem registered in the machine authority was installed but never uninstalled, so
rem its artefacts survived into ship and publish. These run first, while the
rem three tool-bearing gadgets below still exist to drive them.
for /f "usebackq tokens=2" %%G in (`findstr /r /b /c:"gadget " "%MACHINE%machine.gadgets"`) do (
  set "SKIP=0"
  if /i "%%G"=="self" set "SKIP=1"
  if /i "%%G"=="gizmos-and-gadgets" set "SKIP=1"
  if /i "%%G"=="elliot" set "SKIP=1"

  if "!SKIP!"=="0" (
    call :uninstall_if_present "%MACHINE%machine.gadgets" %%G "machine.gizmo gadget %%G"
    if errorlevel 1 exit /b !ERRORLEVEL!
  )
)

call :uninstall_if_present "%MACHINE%machine.gadgets" self "machine.gizmo gadget self"
if errorlevel 1 exit /b %ERRORLEVEL%

call :uninstall_if_present "%MACHINE%machine.gadgets" elliot "machine.gizmo gadget elliot"
if errorlevel 1 exit /b %ERRORLEVEL%

call :uninstall_if_present "%MACHINE%machine.gadgets" gizmos-and-gadgets "machine.gizmo gadget gizmos-and-gadgets"
if errorlevel 1 exit /b %ERRORLEVEL%

echo removing transient operational state
powershell -NoLogo -NoProfile -NonInteractive -ExecutionPolicy Bypass -Command ^
  "$ErrorActionPreference = 'Stop';" ^
  "$root = (Resolve-Path -LiteralPath $env:GIZMOS).Path;" ^
  "$failed = $false;" ^
  "function Remove-Transient([string]$path) {" ^
  "  if (-not (Test-Path -LiteralPath $path)) { return };" ^
  "  try {" ^
  "    $item = Get-Item -LiteralPath $path -Force;" ^
  "    $relative = $item.FullName.Substring($root.Length).TrimStart('\');" ^
  "    Remove-Item -LiteralPath $item.FullName -Recurse -Force -ErrorAction Stop;" ^
  "    Write-Output ('removed transient: ' + $relative);" ^
  "  } catch {" ^
  "    Write-Error ('failed to remove ' + $path + ': ' + $_.Exception.Message);" ^
  "    $script:failed = $true;" ^
  "  }" ^
  "};" ^
  "$fixed = Join-Path $root 'agent-sandbox\run\layer\workspace';" ^
  "Remove-Transient $fixed;" ^
  "$topBackups = Get-ChildItem -LiteralPath $root -Directory -Force | Where-Object { $_.Name -like '*-prev' };" ^
  "foreach ($dir in $topBackups) { Remove-Transient $dir.FullName };" ^
  "$generatedNames = @('.wires-cabal','.wires-verification','.onepush','.onepush-bootstrap','dist-newstyle','.msix','.msi');" ^
  "$dirs = Get-ChildItem -LiteralPath $root -Directory -Recurse -Force -ErrorAction SilentlyContinue | Where-Object {" ^
  "  $_.FullName -notmatch '\\\.forks\\' -and (" ^
  "    $_.Name -like 'mailbox-orphan-backup-*' -or" ^
  "    $_.Name -in $generatedNames -or" ^
  "    ($_.Name -eq 'bin' -and $_.FullName -match '\.wires\\')" ^
  "  )" ^
  "} | Sort-Object { $_.FullName.Length } -Descending;" ^
  "foreach ($dir in $dirs) { Remove-Transient $dir.FullName };" ^
  "$files = Get-ChildItem -LiteralPath $root -File -Recurse -Force -ErrorAction SilentlyContinue | Where-Object {" ^
  "  $_.FullName -notmatch '\\\.forks\\' -and (" ^
  "  $_.Name -in @('documentation.stamp','cabal.project.local','cabal-raw.log') -or" ^
  "  $_.FullName -match '\\.msix\.chunks\\part[^\\]*$' -or" ^
  "  $_.FullName -match '\\.msi\.chunks\\part[^\\]*$'" ^
  "  )" ^
  "};" ^
  "foreach ($file in $files) { Remove-Transient $file.FullName };" ^
  "if ($failed) { exit 1 }"
if errorlevel 1 (
  echo ERROR: one or more transient files could not be removed.
  exit /b %ERRORLEVEL%
)

for %%I in ("%GIZMOS%") do echo uninstalled %%~nxI
exit /b 0

:uninstall_if_present
set "AUTH=%~1"
set "TARGET=%~2"
set "LABEL=%~3"
set "LOCATE=%TEMP%\gizmo-uninstall-%RANDOM%%RANDOM%.txt"

"%RUNTIME%" locate-endpoint "%AUTH%" "%TARGET%" uninstaller > "%LOCATE%" 2>&1
set "RC=%ERRORLEVEL%"
if not "%RC%"=="0" (
  type "%LOCATE%"
  del "%LOCATE%" >nul 2>nul
  exit /b %RC%
)

findstr /c:"resolved-onepush: <none>" "%LOCATE%" >nul
set "MISSING=%ERRORLEVEL%"
del "%LOCATE%" >nul 2>nul

if "%MISSING%"=="0" (
  echo   skip uninstall: %LABEL% has no uninstaller
  exit /b 0
)

echo   elliot uninstall: %LABEL%
rem Elliot resolves elliot.config relative to the working directory, so it must
rem be run from the machine gizmo exactly as installer.bat's :run_elliot does.
rem Without this the first gadget that actually has an uninstaller fails with
rem "elliot config not found: elliot.config" and the whole uninstall aborts.
pushd "%GIZMOS%\machine.gizmo" >nul
if errorlevel 1 (
  echo unable to enter machine gizmo: "%GIZMOS%\machine.gizmo" 1>&2
  exit /b 1
)
"%ELLIOT%" --authority "%AUTH%" --target "%TARGET%" uninstall
set "RUN_RC=%ERRORLEVEL%"
popd >nul
exit /b %RUN_RC%
