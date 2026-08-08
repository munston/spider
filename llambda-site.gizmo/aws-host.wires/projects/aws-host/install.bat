@echo off
setlocal

pushd "%~dp0"

if not exist bin mkdir bin

del /q bin\aws-host-cli.exe 2>nul
if exist bin\aws-host-cli.exe (
  echo Unable to remove bin\aws-host-cli.exe. Stop any running aws-host-cli.exe process and retry.
  exit /b 1
)

del /q bin\daemon-transport-verification.exe 2>nul
del /q bin\llambda-local-connector.exe 2>nul
if exist bin\daemon-transport-verification.exe (
  echo Unable to remove bin\daemon-transport-verification.exe. Stop any running daemon-transport-verification.exe process and retry.
  exit /b 1
)

cabal v2-install exe:aws-host-cli exe:daemon-transport-verification exe:llambda-local-connector --install-method=copy --installdir=bin --overwrite-policy=always
popd
