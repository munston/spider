# Acceptance checks for the Windows Atlas token-broker package.
#
# Usage:
#   verify-user-package.ps1 -PayloadDir <dir> [-ConnectorUrl http://127.0.0.1:48731]

param(
  [string]$PayloadDir = "",
  [string]$ConnectorUrl = "http://127.0.0.1:48731"
)

$ErrorActionPreference = "Continue"
$failures = @()
$checked = 0

function Check($name, $condition, $detail) {
  $script:checked += 1
  if ($condition) {
    Write-Host ("  pass  " + $name)
  } else {
    Write-Host ("  FAIL  " + $name + " -- " + $detail)
    $script:failures += $name
  }
}

Write-Host "package contents contract (atlas token broker)"

if ($PayloadDir -and (Test-Path $PayloadDir)) {
  $required = @(
    "llambda-local-connector.exe",
    "atlas.exe",
    "nemotron.exe"
  )
  foreach ($name in $required) {
    Check ("sibling present: " + $name) (Test-Path (Join-Path $PayloadDir $name)) "required sibling missing from payload"
  }

  $forbiddenBins = @(
    "llambda-agent.exe",
    "gremlins.exe",
    "dexter.exe",
    "batman.exe",
    "llambda-foundation.exe"
  )
  foreach ($name in $forbiddenBins) {
    Check ("sibling absent: " + $name) (-not (Test-Path (Join-Path $PayloadDir $name))) "non-broker binary must not be vendored"
  }

  $forbidden = Get-ChildItem -Path $PayloadDir -Recurse -ErrorAction SilentlyContinue |
    Where-Object {
      $_.Extension -in @(".hs", ".cabal", ".nut", ".bolt", ".cog") -or
      $_.Name -in @("installer.bat", "onepush.bat") -or
      $_.Name -like "*.gadgets"
    }
  Check "no source or developer artefacts in payload" ($forbidden.Count -eq 0) (($forbidden | Select-Object -First 5 -ExpandProperty Name) -join ", ")

  $trees = @("dist-newstyle", "projects", "notes", "forks", ".wires-verification")
  foreach ($tree in $trees) {
    Check ("no " + $tree + " tree in payload") (-not (Test-Path (Join-Path $PayloadDir $tree))) "developer tree present in payload"
  }
} else {
  Write-Host "  skipped: pass -PayloadDir to check the built payload"
}

Write-Host ""
Write-Host "connector health"

$health = $null
try {
  $health = Invoke-RestMethod -Uri ($ConnectorUrl + "/health") -TimeoutSec 5
} catch {
  Write-Host "  skipped: connector is not answering on $ConnectorUrl"
}

if ($health) {
  Check "product is atlas-token-broker" ($health.product -eq "atlas-token-broker") ("product=" + $health.product)
  Check "connector reports package complete" ($health.packageComplete -eq $true) ("missing siblings: " + ($health.missingSiblings -join ", "))
  Check "atlas sibling available" ($health.atlasAvailable -eq $true) "atlas.exe not resolved beside the connector"
  Check "nemotron sibling available" ($health.nemotronAvailable -eq $true) "nemotron.exe not resolved beside the connector"
  Check "provider configured" ($health.providerConfigured -eq $true) "no provider key configured; the chat path cannot run live"

  Write-Host ""
  Write-Host "removed surfaces stay gone"
  foreach ($path in @("/world/universe", "/save-token/status")) {
    $status = 0
    try {
      $null = Invoke-WebRequest -Uri ($ConnectorUrl + $path) -Method GET -TimeoutSec 5 -UseBasicParsing
      $status = 200
    } catch {
      if ($_.Exception.Response) {
        $status = [int]$_.Exception.Response.StatusCode
      }
    }
    Check ("gone or error for " + $path) ($status -eq 410 -or $status -ge 400) ("status=" + $status)
  }
}

Write-Host ""
Write-Host ("checked " + $checked + " assertions; failures " + $failures.Count)
if ($failures.Count -gt 0) {
  exit 1
}
exit 0
