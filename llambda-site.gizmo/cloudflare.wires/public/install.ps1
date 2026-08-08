param([string]$Channel = '')
$ErrorActionPreference = 'Stop'
Write-Host 'llambda bootstrap installer'
Write-Host ''
Write-Host 'This installs the llambda product manager once release artifacts are attached.'
Write-Host 'For now, use the product pages at https://llambda.net/downloads.html to inspect channels and prerequisites.'
if ($Channel -ne '') {
  Write-Host "Requested channel: $Channel"
  Write-Host "Channel endpoint: https://llambda.net/install/$Channel.ps1"
}
