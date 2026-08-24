@echo off
rem LLAMBDA-DESIGN:SITE-PACKAGE-DEPLOY
setlocal EnableExtensions

set "SCRIPT_DIR=%~dp0"
for %%I in ("%SCRIPT_DIR%..") do set "WIRES_ROOT=%%~fI"
for %%I in ("%WIRES_ROOT%\..\..") do set "GIZMOS_ROOT=%%~fI"

set "WORK_ROOT=%WIRES_ROOT%\.msix"
set "PAYLOAD_DIR=%WORK_ROOT%\payload"
set "PACKAGE_DIR=%WORK_ROOT%\package"
set "OUTPUT_DIR=%WIRES_ROOT%\public\install"
set "MSIX_OUT=%PACKAGE_DIR%\llambda-local-connector.msix"
set "CONNECTOR_SOURCE=%GIZMOS_ROOT%\llambda-site.gizmo\aws-host.wires\bin\llambda-local-connector.exe"
rem The signing key lives outside the repository on purpose. Under .msix it was
rem inside a directory that site shipping strips, so a clean destroyed the
rem publisher identity and the next package failed to install everywhere with
rem 0x800B0109. It is also a secret: keeping it out of the tree keeps it out of
rem every shipped archive.
set "PFX_PATH=%LOCALAPPDATA%\llambda\msix-signing\llambda-local-connector-signing.pfx"
if not exist "%LOCALAPPDATA%\llambda\msix-signing" mkdir "%LOCALAPPDATA%\llambda\msix-signing"
rem Carry a key from the old location forward once, so an existing identity is
rem preserved rather than silently replaced.
if not exist "%PFX_PATH%" if exist "%WORK_ROOT%\llambda-local-connector-signing.pfx" (
  move /y "%WORK_ROOT%\llambda-local-connector-signing.pfx" "%PFX_PATH%" >nul
)
set "CER_PATH=%OUTPUT_DIR%\llambda-local-connector.cer"
set "MAKEAPPX_EXE="
set "SIGNTOOL_EXE="
set "WINDOWS_POWERSHELL=%SystemRoot%\System32\WindowsPowerShell\v1.0\powershell.exe"
set "PSModulePath=%ProgramFiles%\WindowsPowerShell\Modules;%SystemRoot%\System32\WindowsPowerShell\v1.0\Modules"

if not exist "%WINDOWS_POWERSHELL%" (
  echo missing Windows PowerShell required for MSIX certificate operations
  exit /b 1
)

for %%I in ("%WORK_ROOT%") do set "RESOLVED_WORK_ROOT=%%~fI"
if /i not "%RESOLVED_WORK_ROOT%"=="%WIRES_ROOT%\.msix" (
  echo refusing to use unexpected MSIX work root: %RESOLVED_WORK_ROOT%
  exit /b 1
)

for /f "usebackq delims=" %%W in (`powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%SCRIPT_DIR%find-makeappx.ps1"`) do set "MAKEAPPX_EXE=%%W"
if not defined MAKEAPPX_EXE (
  echo missing Windows SDK MakeAppx.exe
  echo Install the Windows 10 or Windows 11 SDK, then rerun this script.
  exit /b 1
)

for /f "usebackq delims=" %%W in (`powershell.exe -NoProfile -ExecutionPolicy Bypass -File "%SCRIPT_DIR%find-signtool.ps1"`) do set "SIGNTOOL_EXE=%%W"
if not defined SIGNTOOL_EXE (
  echo missing Windows SDK SignTool.exe
  echo Install the Windows 10 or Windows 11 SDK, then rerun this script.
  exit /b 1
)

if not exist "%OUTPUT_DIR%" mkdir "%OUTPUT_DIR%" || exit /b 1
if exist "%OUTPUT_DIR%\llambda-local-connector.msix.chunks" rmdir /s /q "%OUTPUT_DIR%\llambda-local-connector.msix.chunks"
if exist "%OUTPUT_DIR%\llambda-local-connector.msix.manifest.json" del /f /q "%OUTPUT_DIR%\llambda-local-connector.msix.manifest.json"
if exist "%OUTPUT_DIR%\llambda-local-connector-install.ps1" del /f /q "%OUTPUT_DIR%\llambda-local-connector-install.ps1"
if exist "%OUTPUT_DIR%\llambda-local-connector-setup.cmd" del /f /q "%OUTPUT_DIR%\llambda-local-connector-setup.cmd"
if exist "%OUTPUT_DIR%\llambda-local-connector.cer" del /f /q "%OUTPUT_DIR%\llambda-local-connector.cer"
if exist "%PAYLOAD_DIR%" rmdir /s /q "%PAYLOAD_DIR%"
if exist "%PACKAGE_DIR%" rmdir /s /q "%PACKAGE_DIR%"
mkdir "%PAYLOAD_DIR%" || exit /b 1
mkdir "%PACKAGE_DIR%" || exit /b 1

rem The package ships the connector and llambda-micron, and nothing else.
rem Elliot is a library dependency of micron and is never shipped as an exe:
rem micron links it, so there is no elliot.exe and no gizmo-runtime here.
call :copy_payload "%CONNECTOR_SOURCE%" || exit /b 1
call :copy_payload "%GIZMOS_ROOT%\llambda-site.gizmo\llambda-micron.wires\bin\llambda-micron.exe" || exit /b 1

set "CONNECTOR_VERSION="
"%CONNECTOR_SOURCE%" version > "%WORK_ROOT%\connector-source-version.txt"
if errorlevel 1 exit /b %ERRORLEVEL%
set /p CONNECTOR_VERSION=<"%WORK_ROOT%\connector-source-version.txt"
if not defined CONNECTOR_VERSION (
  echo packaged connector did not report a version: %CONNECTOR_SOURCE% 1>&2
  exit /b 1
)
set "PAYLOAD_VERSION="
"%PAYLOAD_DIR%\llambda-local-connector.exe" version > "%WORK_ROOT%\connector-payload-version.txt"
if errorlevel 1 exit /b %ERRORLEVEL%
set /p PAYLOAD_VERSION=<"%WORK_ROOT%\connector-payload-version.txt"
if not "%PAYLOAD_VERSION%"=="%CONNECTOR_VERSION%" (
  echo packaged connector version mismatch: source=%CONNECTOR_VERSION% payload=%PAYLOAD_VERSION% 1>&2
  exit /b 1
)
echo packaging connector version %CONNECTOR_VERSION%

> "%PAYLOAD_DIR%\README.txt" (
  echo llambda connector
  echo Launch llambda Local Connector from the Start menu to serve http://127.0.0.1:48731.
  echo Configure a provider key: llambda-local-connector.exe configure --provider nemotron --api-key API_KEY
  echo.
  echo This package vendors only the connector and llambda-micron.exe.
  echo llambda-micron.exe --list shows the lifecycle commands it exposes.
  echo It does not vendor Elliot as an executable, Dexter, gremlins,
  echo llambda-agent, or the source tree.
)

echo verifying package contents contract
for %%R in (llambda-local-connector.exe llambda-micron.exe) do (
  if not exist "%PAYLOAD_DIR%\%%R" (
    echo package contract violated: required sibling missing: %%R 1>&2
    exit /b 1
  )
)
rem Hard fail on anything beyond the two shipped binaries. elliot.exe and
rem gizmo-runtime.exe are listed because Elliot is a library dependency here:
rem finding either as an executable means the packaging contract has slipped.
for %%F in (llambda-agent.exe gremlins.exe dexter.exe batman.exe llambda-foundation.exe atlas.exe nemotron.exe elliot.exe gizmo-runtime.exe) do (
  if exist "%PAYLOAD_DIR%\%%F" (
    echo package contract violated: non-broker binary present: %%F 1>&2
    exit /b 1
  )
)
for %%F in (*.hs *.cabal *.nut *.bolt *.cog *.gadgets installer.bat onepush.bat) do (
  if exist "%PAYLOAD_DIR%\%%F" (
    echo package contract violated: developer artefact in payload: %%F 1>&2
    exit /b 1
  )
)
for %%D in (dist-newstyle projects notes forks .wires-verification .gremlins-evaluation) do (
  if exist "%PAYLOAD_DIR%\%%D\" (
    echo package contract violated: source or state tree in payload: %%D 1>&2
    exit /b 1
  )
)
echo package contents contract satisfied

rem The manifest version comes from the executable copied above. This prevents
rem an updated MSIX identity from wrapping an older connector binary.
"%WINDOWS_POWERSHELL%" -NoProfile -ExecutionPolicy Bypass -File "%SCRIPT_DIR%write-appx-manifest.ps1" -PayloadDir "%PAYLOAD_DIR%" -Version "%CONNECTOR_VERSION%"
if errorlevel 1 exit /b %ERRORLEVEL%

if exist "%MSIX_OUT%" del /f /q "%MSIX_OUT%"
echo building MSIX with Windows SDK MakeAppx.exe
"%MAKEAPPX_EXE%" pack /o /d "%PAYLOAD_DIR%" /p "%MSIX_OUT%"
if errorlevel 1 goto failed
if not exist "%MSIX_OUT%" (
  echo expected MSIX was not created: %MSIX_OUT%
  exit /b 1
)

echo signing MSIX with Windows SDK SignTool.exe
"%WINDOWS_POWERSHELL%" -NoProfile -ExecutionPolicy Bypass -File "%SCRIPT_DIR%sign-msix-package.ps1" -PackagePath "%MSIX_OUT%" -SignToolPath "%SIGNTOOL_EXE%" -PfxPath "%PFX_PATH%" -CerPath "%CER_PATH%"
if errorlevel 1 goto failed

"%SIGNTOOL_EXE%" verify /pa /v "%MSIX_OUT%"
if errorlevel 1 goto failed

echo writing Pages-compatible MSIX chunks and installer
"%WINDOWS_POWERSHELL%" -NoProfile -ExecutionPolicy Bypass -File "%SCRIPT_DIR%write-local-connector-web-install.ps1" -MsixPath "%MSIX_OUT%" -CerPath "%CER_PATH%" -InstallDir "%OUTPUT_DIR%"
if errorlevel 1 goto failed

if not exist "%OUTPUT_DIR%\llambda-local-connector.msix.manifest.json" goto missing_web_output
if not exist "%OUTPUT_DIR%\llambda-local-connector-install.ps1" goto missing_web_output
if not exist "%OUTPUT_DIR%\llambda-local-connector-setup.cmd" goto missing_web_output

echo packaged signed connector MSIX (llambda connector %CONNECTOR_VERSION%)
exit /b 0

:copy_payload
if not exist "%~1" (
  echo missing installed bin: %~1
  exit /b 1
)
copy /y "%~1" "%PAYLOAD_DIR%\" >nul
exit /b %ERRORLEVEL%

:missing_web_output
echo expected web-install outputs were not created in %OUTPUT_DIR%
exit /b 1

:failed
set "STATUS=%ERRORLEVEL%"
echo MSIX packaging failed.
exit /b %STATUS%
