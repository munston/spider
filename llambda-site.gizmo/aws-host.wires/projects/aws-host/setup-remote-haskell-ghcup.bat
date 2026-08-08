@echo off
setlocal

set "INSTANCE_ID=i-0180c745f8e0c9787"
set "LOG_FILE=setup-remote-haskell-ghcup.log"
set "ERR_FILE=setup-remote-haskell-ghcup.err.log"
set "PID_FILE=setup-remote-haskell-ghcup.pid"

echo Setting up remote Haskell toolchain on %INSTANCE_ID%...
echo Log: %CD%\%LOG_FILE%
echo PID: %CD%\%PID_FILE%

powershell -NoProfile -ExecutionPolicy Bypass -Command ^
  "$exe = Join-Path (Get-Location) 'bin\aws-host-cli.exe';" ^
  "$out = Join-Path (Get-Location) '%LOG_FILE%';" ^
  "$err = Join-Path (Get-Location) '%ERR_FILE%';" ^
  "$pidFile = Join-Path (Get-Location) '%PID_FILE%';" ^
  "$p = Start-Process -FilePath $exe -ArgumentList @('setup-remote-haskell','%INSTANCE_ID%') -RedirectStandardOutput $out -RedirectStandardError $err -PassThru;" ^
  "Set-Content -Path $pidFile -Value $p.Id;" ^
  "Write-Host ('aws-host-cli pid: ' + $p.Id);" ^
  "$p.WaitForExit();" ^
  "exit $p.ExitCode"
set "SETUP_EXIT=%ERRORLEVEL%"

type "%LOG_FILE%"
if exist "%ERR_FILE%" type "%ERR_FILE%"
exit /b %SETUP_EXIT%
