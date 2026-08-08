param(
  [Parameter(Mandatory = $true)][string]$Source,
  [Parameter(Mandatory = $true)][string]$TargetModule,
  [Parameter(Mandatory = $true)][string[]]$Selectors,
  [string]$ImportLine = ""
)

$ErrorActionPreference = "Stop"
$machine = Split-Path -Parent $PSScriptRoot
$elliot = Join-Path $machine "elliot.bat"
$apply = Join-Path $PSScriptRoot "apply-module-transfer-patch.ps1"
$tmp = Join-Path $env:TEMP ("elliot-mt-" + [guid]::NewGuid().ToString() + ".json")

Push-Location $machine
try {
  $args = @("module-transfer-patch", $Source, $TargetModule) + $Selectors
  $json = & $elliot @args 2>&1 | Out-String
  if ($json -notmatch 'LS_FORK_JSON_PATCH_V1') {
    throw ("module-transfer-patch failed:`n" + $json)
  }
  $start = $json.IndexOf('{')
  $end = $json.LastIndexOf('}')
  if ($start -lt 0 -or $end -le $start) { throw "could not locate JSON payload" }
  $payload = $json.Substring($start, $end - $start + 1)
  Set-Content -LiteralPath $tmp -Value $payload -Encoding UTF8 -NoNewline
  & $apply -JsonPath $tmp
  if ($ImportLine) {
    $srcPath = Resolve-Path $Source
    $text = Get-Content -LiteralPath $srcPath -Raw -Encoding UTF8
    if ($text -notmatch [regex]::Escape($ImportLine)) {
      $text = $text -replace '(?m)^(module Gremlins\r?\nwhere\r?\n)', "`$1$ImportLine`r`n"
      Set-Content -LiteralPath $srcPath -Value $text -Encoding UTF8 -NoNewline
      Write-Output ("import-added: " + $ImportLine)
    }
  }
}
finally {
  Pop-Location
  if (Test-Path -LiteralPath $tmp) { Remove-Item -LiteralPath $tmp -Force }
}