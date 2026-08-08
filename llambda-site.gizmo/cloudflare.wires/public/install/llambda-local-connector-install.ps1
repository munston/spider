$ErrorActionPreference = 'Stop'

$baseUrl = 'https://llambda.net/install'
$chunkCount = 1
$expectedSha256 = '9527df5e4b2abaec7b556a76710c5e4edd85a3a6b6f2547d27c031633b6c4d9b'
$work = Join-Path $env:TEMP 'llambda-local-connector-install'
$chunkDir = Join-Path $work 'chunks'
$msix = Join-Path $work 'llambda-local-connector.msix'
$cer = Join-Path $work 'llambda-local-connector.cer'

function Get-Sha256Hex([string]$Path) {
  $sha256 = [System.Security.Cryptography.SHA256]::Create()
  try {
    $stream = [System.IO.File]::OpenRead($Path)
    try {
      return -join ($sha256.ComputeHash($stream) | ForEach-Object { $_.ToString('x2') })
    } finally {
      $stream.Dispose()
    }
  } finally {
    $sha256.Dispose()
  }
}

New-Item -ItemType Directory -Force -Path $chunkDir | Out-Null

Write-Host 'Downloading llambda Local Connector for Windows...'
for ($i = 1; $i -le $chunkCount; $i++) {
  $name = 'part{0:D3}' -f $i
  $url = "$baseUrl/llambda-local-connector.msix.chunks/$name"
  $out = Join-Path $chunkDir $name
  Invoke-WebRequest -Uri $url -OutFile $out
}

Invoke-WebRequest -Uri "$baseUrl/llambda-local-connector.cer" -OutFile $cer

if (Test-Path -LiteralPath $msix) {
  Remove-Item -LiteralPath $msix -Force
}

$output = [System.IO.File]::Open($msix, [System.IO.FileMode]::Create, [System.IO.FileAccess]::Write)
try {
  for ($i = 1; $i -le $chunkCount; $i++) {
    $name = 'part{0:D3}' -f $i
    $part = Join-Path $chunkDir $name
    $bytes = [System.IO.File]::ReadAllBytes($part)
    $output.Write($bytes, 0, $bytes.Length)
  }
} finally {
  $output.Dispose()
}

$actualSha256 = Get-Sha256Hex $msix
if ($actualSha256 -ne $expectedSha256) {
  throw "Downloaded MSIX hash mismatch. Expected $expectedSha256 but got $actualSha256."
}

Write-Host 'Trusting llambda local connector signing certificate in Local Computer Trusted People...'
& certutil.exe -addstore TrustedPeople $cer | Out-Null
if ($LASTEXITCODE -ne 0) {
  exit $LASTEXITCODE
}

Write-Host 'Installing llambda Local Connector...'
Add-AppxPackage -Path $msix
Write-Host 'llambda Local Connector installed.'