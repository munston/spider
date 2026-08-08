@echo off
setlocal
pushd "%~dp0.."

if "%~1"=="" (
  echo Usage: scripts\02-setup-remote-haskell.bat ^<server-name^>
  popd
  exit /b 2
)

set "SERVER_NAME=%~1"
set "STATE_DIR=managed\%SERVER_NAME%"
if not exist "%STATE_DIR%" mkdir "%STATE_DIR%"

echo Setting up remote Haskell for %SERVER_NAME%...
powershell -NoProfile -ExecutionPolicy Bypass -Command ^
  "$exe = (Resolve-Path 'scripts\run-cli.bat').Path;" ^
  "$out = Join-Path (Resolve-Path '%STATE_DIR%') '02-setup-remote-haskell.log';" ^
  "$err = Join-Path (Resolve-Path '%STATE_DIR%') '02-setup-remote-haskell.err.log';" ^
  "$pidFile = Join-Path (Resolve-Path '%STATE_DIR%') '02-setup-remote-haskell.pid';" ^
  "$p = Start-Process -FilePath $exe -ArgumentList @('setup-remote-haskell') -RedirectStandardOutput $out -RedirectStandardError $err -PassThru;" ^
  "Set-Content -Path $pidFile -Value $p.Id;" ^
  "Write-Host ('pid: ' + $p.Id);" ^
  "$p.WaitForExit();" ^
  "exit $p.ExitCode"
set "STAGE_EXIT=%ERRORLEVEL%"

type "%STATE_DIR%\02-setup-remote-haskell.log"
if exist "%STATE_DIR%\02-setup-remote-haskell.err.log" type "%STATE_DIR%\02-setup-remote-haskell.err.log"
popd
exit /b %STAGE_EXIT%
