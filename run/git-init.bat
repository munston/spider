@echo off
rem Initialize this .gizmos collection as its own governed Git repository.
rem The active collection and adjacent bare origin are derived from this file.

setlocal EnableExtensions EnableDelayedExpansion

for %%I in ("%~dp0..") do set "ACTIVE=%%~fI"
for %%I in ("%ACTIVE%") do set "COLLECTION=%%~nxI"
set "ORIGIN=%ACTIVE%-origin.git"

where git >nul 2>nul
if errorlevel 1 (
  echo Git was not found on PATH. 1>&2
  exit /b 1
)

echo.
echo Initializing governed gizmos repository
echo   active:     %ACTIVE%
echo   collection: %COLLECTION%
echo   origin:     %ORIGIN%
echo.

if exist "%ACTIVE%\.git" (
  for /f "delims=" %%I in ('git -C "%ACTIVE%" rev-parse --show-toplevel 2^>nul') do set "TOP=%%~fI"
  if /i not "!TOP!"=="%ACTIVE%" (
    echo Existing Git metadata does not resolve to the collection root. 1>&2
    echo   resolved root: "!TOP!" 1>&2
    exit /b 1
  )
) else (
  echo [1/6] initialize active repository
  git -C "%ACTIVE%" init -b main
  if errorlevel 1 exit /b 1
)

for /f "delims=" %%I in ('git -C "%ACTIVE%" symbolic-ref --short HEAD 2^>nul') do set "BRANCH=%%I"
if not defined BRANCH (
  git -C "%ACTIVE%" checkout -b main
  if errorlevel 1 exit /b 1
  set "BRANCH=main"
)
if /i not "!BRANCH!"=="main" (
  echo [2/6] normalize branch to main
  git -C "%ACTIVE%" branch -M main
  if errorlevel 1 exit /b 1
)

for /f "delims=" %%I in ('git -C "%ACTIVE%" config --get user.name 2^>nul') do set "GIT_NAME=%%I"
if not defined GIT_NAME git -C "%ACTIVE%" config user.name "%USERNAME%"
for /f "delims=" %%I in ('git -C "%ACTIVE%" config --get user.email 2^>nul') do set "GIT_EMAIL=%%I"
if not defined GIT_EMAIL git -C "%ACTIVE%" config user.email "%USERNAME%@localhost"

echo [3/6] record collection contents
git -C "%ACTIVE%" add -A
if errorlevel 1 exit /b 1

git -C "%ACTIVE%" rev-parse --verify HEAD >nul 2>nul
if errorlevel 1 (
  git -C "%ACTIVE%" commit -m "Initialize %COLLECTION%"
  if errorlevel 1 exit /b 1
) else (
  git -C "%ACTIVE%" diff --cached --quiet
  if errorlevel 1 (
    git -C "%ACTIVE%" commit -m "Initialize %COLLECTION%"
    if errorlevel 1 exit /b 1
  )
)

if exist "%ORIGIN%\HEAD" (
  echo [4/6] use existing governed origin
  git --git-dir="%ORIGIN%" rev-parse --is-bare-repository >nul 2>nul
  if errorlevel 1 (
    echo Existing origin path is not a bare Git repository: "%ORIGIN%" 1>&2
    exit /b 1
  )
) else (
  if exist "%ORIGIN%" (
    echo Origin path exists but is not a governed bare repository: "%ORIGIN%" 1>&2
    exit /b 1
  )
  echo [4/6] create governed bare origin
  git clone --bare "%ACTIVE%" "%ORIGIN%"
  if errorlevel 1 exit /b 1
)

echo [5/6] configure origin
git -C "%ACTIVE%" remote get-url origin >nul 2>nul
if errorlevel 1 (
  git -C "%ACTIVE%" remote add origin "%ORIGIN%"
) else (
  git -C "%ACTIVE%" remote set-url origin "%ORIGIN%"
)
if errorlevel 1 exit /b 1

echo [6/6] publish main
git -C "%ACTIVE%" push -u origin main
if errorlevel 1 exit /b 1

echo.
echo initialized governed collection: %COLLECTION%
echo lander origin: "%ORIGIN%"
endlocal
exit /b 0
