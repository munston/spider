$ErrorActionPreference = 'SilentlyContinue'

$candidates = @()
$programFilesX86 = ${env:ProgramFiles(x86)}

if ($programFilesX86) {
  $candidates += Join-Path $programFilesX86 'Windows Kits\10\App Certification Kit\signtool.exe'
  $kits = Join-Path $programFilesX86 'Windows Kits\10\bin'
  if (Test-Path -LiteralPath $kits) {
    $candidates += Get-ChildItem -LiteralPath $kits -Recurse -Filter signtool.exe |
      Where-Object { $_.FullName -match '\\x64\\signtool\.exe$' } |
      Sort-Object FullName -Descending |
      Select-Object -ExpandProperty FullName
  }
}

$pathHit = Get-Command signtool.exe -ErrorAction SilentlyContinue
if ($pathHit) {
  $candidates += $pathHit.Source
}

$found = $candidates |
  Where-Object { $_ -and (Test-Path -LiteralPath $_) } |
  Select-Object -First 1

if ($found) {
  Write-Output $found
  exit 0
}

exit 1
