$ErrorActionPreference = 'SilentlyContinue'

$commands = @{}
foreach ($name in @('candle.exe', 'light.exe')) {
  $hit = Get-Command $name -ErrorAction SilentlyContinue
  if ($hit) {
    $commands[$name] = $hit.Source
  }
}

$roots = @(
  "${env:ProgramFiles(x86)}\WiX Toolset v3.14\bin",
  "${env:ProgramFiles(x86)}\WiX Toolset v3.11\bin",
  "${env:ProgramFiles}\WiX Toolset v3.14\bin",
  "${env:ProgramFiles}\WiX Toolset v3.11\bin"
) | Where-Object { $_ -and (Test-Path -LiteralPath $_) }

foreach ($root in $roots) {
  foreach ($name in @('candle.exe', 'light.exe')) {
    if (-not $commands.ContainsKey($name)) {
      $candidate = Join-Path $root $name
      if (Test-Path -LiteralPath $candidate) {
        $commands[$name] = $candidate
      }
    }
  }
}

if ($commands.ContainsKey('candle.exe') -and $commands.ContainsKey('light.exe')) {
  Write-Output $commands['candle.exe']
  Write-Output $commands['light.exe']
  exit 0
}

exit 1
