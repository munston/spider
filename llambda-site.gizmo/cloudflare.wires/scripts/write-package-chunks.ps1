param(
  [Parameter(Mandatory=$true)][string]$PackagePath,
  [Parameter(Mandatory=$true)][string]$InstallDir,
  [Parameter(Mandatory=$true)][string]$PackageName,
  [int]$ChunkBytes = 20971520
)

$ErrorActionPreference = 'Stop'

$package = (Resolve-Path -LiteralPath $PackagePath).Path
$installRoot = (Resolve-Path -LiteralPath $InstallDir).Path
$chunkDir = Join-Path $installRoot "$PackageName.chunks"
$manifest = Join-Path $installRoot "$PackageName.manifest.json"

New-Item -ItemType Directory -Force -Path $chunkDir | Out-Null
Get-ChildItem -LiteralPath $chunkDir -File -ErrorAction SilentlyContinue | Remove-Item -Force

$buffer = New-Object byte[] $ChunkBytes
$stream = [System.IO.File]::OpenRead($package)
try {
  $index = 0
  while (($read = $stream.Read($buffer, 0, $buffer.Length)) -gt 0) {
    $index++
    $chunk = Join-Path $chunkDir ('part{0:D3}' -f $index)
    $out = [System.IO.File]::Open($chunk, [System.IO.FileMode]::Create, [System.IO.FileAccess]::Write)
    try {
      $out.Write($buffer, 0, $read)
    } finally {
      $out.Dispose()
    }
  }
} finally {
  $stream.Dispose()
}

$hash = (Get-FileHash -Algorithm SHA256 -LiteralPath $package).Hash
$chunks = Get-ChildItem -LiteralPath $chunkDir -File | Sort-Object Name
$totalBytes = ($chunks | Measure-Object -Property Length -Sum).Sum
$manifestValue = [ordered]@{
  package = $PackageName
  sha256 = $hash
  bytes = $totalBytes
  chunks = @($chunks | ForEach-Object { [ordered]@{ name = $_.Name; bytes = $_.Length } })
}
$manifestValue | ConvertTo-Json -Depth 4 | Set-Content -LiteralPath $manifest -Encoding ASCII

Remove-Item -LiteralPath $package -Force
