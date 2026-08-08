$ErrorActionPreference = 'Stop'

$url = 'https://github.com/wixtoolset/wix/releases/download/v7.0.0/wix-cli-x64.msi'
$expectedSha256 = '16FF3857255E0FFA118D90E6D3A20E47499E55CDA109853B5AAC4700735F0293'
$installer = Join-Path $env:TEMP 'wix-cli-x64-7.0.0.msi'
$log = Join-Path $env:TEMP 'wix-cli-x64-7.0.0-install.log'

Invoke-WebRequest -Uri $url -OutFile $installer
$sha256 = [System.Security.Cryptography.SHA256]::Create()
try {
  $stream = [System.IO.File]::OpenRead($installer)
  try {
    $actualSha256 = -join ($sha256.ComputeHash($stream) | ForEach-Object { $_.ToString('X2') })
  } finally {
    $stream.Dispose()
  }
} finally {
  $sha256.Dispose()
}
if ($actualSha256 -ne $expectedSha256) {
  throw "WiX CLI installer hash mismatch. Expected $expectedSha256 but got $actualSha256."
}

$process = Start-Process -FilePath msiexec.exe -ArgumentList @('/i', $installer, '/qn', '/norestart', '/L*v', $log) -PassThru -Wait
if ($process.ExitCode -ne 0) {
  if ($process.ExitCode -eq 1618) {
    throw "WiX CLI MSI install failed because another Windows Installer transaction is already in progress (1618). Close other installers or reboot Windows, then rerun deploy. Log: $log"
  }
  throw "WiX CLI MSI install failed with exit code $($process.ExitCode). Log: $log"
}

Write-Host "WiX CLI installed. Log: $log"
