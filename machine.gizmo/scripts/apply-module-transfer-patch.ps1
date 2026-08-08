param(
  [Parameter(Mandatory = $true)][string]$JsonPath
)

$raw = Get-Content -LiteralPath $JsonPath -Raw -Encoding UTF8
$obj = $raw | ConvertFrom-Json
if ($obj.format -ne "LS_FORK_JSON_PATCH_V1") {
  throw "unexpected patch format: $($obj.format)"
}
foreach ($entry in $obj.files) {
  $path = $entry.path -replace '/', '\'
  if (-not [System.IO.Path]::IsPathRooted($path)) {
    $path = Join-Path (Get-Location) $path
  }
  $dir = Split-Path -Parent $path
  if ($dir -and -not (Test-Path -LiteralPath $dir)) {
    New-Item -ItemType Directory -Path $dir -Force | Out-Null
  }
  Set-Content -LiteralPath $path -Value $entry.content -Encoding UTF8 -NoNewline
  Write-Output ("applied: " + $path)
}