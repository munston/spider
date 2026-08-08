$ErrorActionPreference = 'SilentlyContinue'

$hit = Get-Command wix.exe -ErrorAction SilentlyContinue
if ($hit) {
  Write-Output $hit.Source
  exit 0
}

$roots = @(
  "$env:LOCALAPPDATA\Microsoft\WinGet\Packages",
  "$env:ProgramFiles\WiX Toolset",
  "${env:ProgramFiles(x86)}\WiX Toolset",
  "$env:ProgramFiles",
  "${env:ProgramFiles(x86)}"
) | Where-Object { $_ -and (Test-Path -LiteralPath $_) }

foreach ($root in $roots) {
  $found = Get-ChildItem -LiteralPath $root -Recurse -Filter wix.exe -ErrorAction SilentlyContinue |
    Sort-Object FullName -Descending |
    Select-Object -First 1
  if ($found) {
    Write-Output $found.FullName
    exit 0
  }
}

exit 1
