@echo off
net session >nul 2>nul
if errorlevel 1 (
  powershell -NoProfile -ExecutionPolicy Bypass -Command "Start-Process -FilePath '%~f0' -Verb RunAs"
  exit /b 0
)
cd /d C:\Users\guyas\Desktop\codebase\11\machine.gizmos
call llambda-site.gizmo\cloudflare.wires\scripts\deploy-site.bat
