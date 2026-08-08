@echo off
setlocal

"C:\Users\guyas\Desktop\my_code\aws-host\bin\aws-host-cli.exe" "node-ping demo"
if errorlevel 1 (
  echo daemon stopped as expected
  exit /b 0
)

echo daemon still responds; expected cleanup to stop it
exit /b 1
