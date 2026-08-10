param(
  [Parameter(Mandatory=$true)][string]$MsixPath,
  [Parameter(Mandatory=$true)][string]$CerPath,
  [Parameter(Mandatory=$true)][string]$InstallDir,
  [string]$BaseUrl = 'https://llambda.net/install',
  [int]$ChunkBytes = 20971520
)

$ErrorActionPreference = 'Stop'

$msix = (Resolve-Path -LiteralPath $MsixPath).Path
$cer = (Resolve-Path -LiteralPath $CerPath).Path
$installRoot = (Resolve-Path -LiteralPath $InstallDir).Path
$chunkDir = Join-Path $installRoot 'llambda-local-connector.msix.chunks'
New-Item -ItemType Directory -Force -Path $chunkDir | Out-Null
Get-ChildItem -LiteralPath $chunkDir -File -ErrorAction SilentlyContinue | Remove-Item -Force

$buffer = New-Object byte[] $ChunkBytes
$stream = [System.IO.File]::OpenRead($msix)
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

$sha256 = [System.Security.Cryptography.SHA256]::Create()
try {
  $hashStream = [System.IO.File]::OpenRead($msix)
  try {
    $hash = -join ($sha256.ComputeHash($hashStream) | ForEach-Object { $_.ToString('x2') })
  } finally {
    $hashStream.Dispose()
  }
} finally {
  $sha256.Dispose()
}
$chunks = Get-ChildItem -LiteralPath $chunkDir -File | Sort-Object Name
$chunkCount = ($chunks | Measure-Object).Count
$totalBytes = ($chunks | Measure-Object -Property Length -Sum).Sum
$leaf = Split-Path -Leaf $cer
$installer = Join-Path $installRoot 'llambda-local-connector-install.ps1'
$setupCmd = Join-Path $installRoot 'llambda-local-connector-setup.cmd'
$manifest = Join-Path $installRoot 'llambda-local-connector.msix.manifest.json'

$manifestValue = [ordered]@{
  package = 'llambda-local-connector.msix'
  sha256 = $hash
  bytes = $totalBytes
  chunks = @($chunks | ForEach-Object { [ordered]@{ name = $_.Name; bytes = $_.Length } })
}
$manifestValue | ConvertTo-Json -Depth 4 | Set-Content -LiteralPath $manifest -Encoding UTF8

$script = @"
`$ErrorActionPreference = 'Stop'

`$baseUrl = '$BaseUrl'
`$chunkCount = $chunkCount
`$expectedSha256 = '$hash'
`$work = Join-Path `$env:TEMP 'llambda-local-connector-install'
`$chunkDir = Join-Path `$work 'chunks'
`$msix = Join-Path `$work 'llambda-local-connector.msix'
`$cer = Join-Path `$work '$leaf'

function Get-Sha256Hex([string]`$Path) {
  `$sha256 = [System.Security.Cryptography.SHA256]::Create()
  try {
    `$stream = [System.IO.File]::OpenRead(`$Path)
    try {
      return -join (`$sha256.ComputeHash(`$stream) | ForEach-Object { `$_.ToString('x2') })
    } finally {
      `$stream.Dispose()
    }
  } finally {
    `$sha256.Dispose()
  }
}

New-Item -ItemType Directory -Force -Path `$chunkDir | Out-Null

Write-Host 'Downloading llambda Local Connector for Windows...'
for (`$i = 1; `$i -le `$chunkCount; `$i++) {
  `$name = 'part{0:D3}' -f `$i
  `$url = "`$baseUrl/llambda-local-connector.msix.chunks/`$name"
  `$out = Join-Path `$chunkDir `$name
  Invoke-WebRequest -Uri `$url -OutFile `$out
}

Invoke-WebRequest -Uri "`$baseUrl/$leaf" -OutFile `$cer

if (Test-Path -LiteralPath `$msix) {
  Remove-Item -LiteralPath `$msix -Force
}

`$output = [System.IO.File]::Open(`$msix, [System.IO.FileMode]::Create, [System.IO.FileAccess]::Write)
try {
  for (`$i = 1; `$i -le `$chunkCount; `$i++) {
    `$name = 'part{0:D3}' -f `$i
    `$part = Join-Path `$chunkDir `$name
    `$bytes = [System.IO.File]::ReadAllBytes(`$part)
    `$output.Write(`$bytes, 0, `$bytes.Length)
  }
} finally {
  `$output.Dispose()
}

`$actualSha256 = Get-Sha256Hex `$msix
if (`$actualSha256 -ne `$expectedSha256) {
  throw "Downloaded MSIX hash mismatch. Expected `$expectedSha256 but got `$actualSha256."
}

Write-Host 'Trusting llambda local connector signing certificate in Local Computer Trusted People...'
& certutil.exe -addstore TrustedPeople `$cer | Out-Null
if (`$LASTEXITCODE -ne 0) {
  exit `$LASTEXITCODE
}

Write-Host 'Installing llambda Local Connector...'
Add-AppxPackage -Path `$msix
Write-Host 'llambda Local Connector installed.'

# Start it straight away. The connector only watches Downloads while it is
# running, so an install that leaves it closed looks identical to one that
# failed: a patch downloaded afterwards is never seen, and no result comes back
# to say why. Launching here makes a successful install visible.
Write-Host 'Starting llambda Local Connector...'
`$package = Get-AppxPackage | Where-Object { `$_.Name -like '*llambda*' } | Select-Object -First 1
if (`$package) {
  try {
    `$manifest = Get-AppxPackageManifest `$package
    `$appId = `$manifest.Package.Applications.Application.Id | Select-Object -First 1
    if (`$appId) {
      Start-Process ('shell:AppsFolder\{0}!{1}' -f `$package.PackageFamilyName, `$appId)
      Write-Host 'llambda Local Connector started. Keep its window open while using llambda.net.'
    } else {
      Write-Host 'Installed, but no application id was found. Launch it from the Start menu.'
    }
  } catch {
    Write-Host "Installed, but could not start automatically: `$(`$_.Exception.Message)"
    Write-Host 'Launch llambda Local Connector from the Start menu.'
  }
} else {
  Write-Host 'Installed, but the package could not be located. Launch it from the Start menu.'
}
"@

[System.IO.File]::WriteAllText($installer, $script, [System.Text.UTF8Encoding]::new($false))

$cmd = @"
@echo off
set "LLAMBDA_INSTALLER=%TEMP%\llambda-local-connector-install.ps1"
powershell.exe -NoProfile -ExecutionPolicy Bypass -Command "Invoke-WebRequest -Uri '$BaseUrl/llambda-local-connector-install.ps1' -OutFile `$env:LLAMBDA_INSTALLER"
if errorlevel 1 exit /b %ERRORLEVEL%
powershell.exe -NoProfile -ExecutionPolicy Bypass -Command "Start-Process -FilePath 'powershell.exe' -Verb RunAs -Wait -ArgumentList @('-NoProfile','-ExecutionPolicy','Bypass','-File',`$env:LLAMBDA_INSTALLER)"
pause
"@

[System.IO.File]::WriteAllText($setupCmd, $cmd, [System.Text.ASCIIEncoding]::new())

Remove-Item -LiteralPath $msix -Force
