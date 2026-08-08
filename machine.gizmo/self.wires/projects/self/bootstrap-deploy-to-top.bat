@echo off
setlocal
for %%I in ("%~dp0..\..\..\..") do set "MACHINE_GIZMOS=%%~fI"
cd /d "%MACHINE_GIZMOS%" || exit /b 1
call "machine.gizmo\self.wires\projects\self\buttons\deploy-to-projects.bat"
if errorlevel 1 exit /b %ERRORLEVEL%
call "machine.gizmo\self.wires\projects\self\deploy-to-top.bat"
exit /b %ERRORLEVEL%
