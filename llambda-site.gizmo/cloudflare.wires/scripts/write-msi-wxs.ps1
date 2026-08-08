param(
  [Parameter(Mandatory=$true)][string]$PayloadDir,
  [Parameter(Mandatory=$true)][string]$WxsPath,
  [string]$Version = '0.1.0'
)

$ErrorActionPreference = 'Stop'

$payload = (Resolve-Path -LiteralPath $PayloadDir).Path
$wxs = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($WxsPath)

$files = @(
  @{ Id = 'FileBatman'; Name = 'batman.exe'; Source = Join-Path $payload 'batman.exe'; Guid = '8D420389-A2F9-49B0-BA28-9D7010565D44' },
  @{ Id = 'FileAtlas'; Name = 'atlas.exe'; Source = Join-Path $payload 'atlas.exe'; Guid = 'F45CC04D-12D8-4D4A-8690-22127E8DDD08' },
  @{ Id = 'FileLlambdaAgent'; Name = 'llambda-agent.exe'; Source = Join-Path $payload 'llambda-agent.exe'; Guid = '0790132B-8E3C-44B2-9C67-2E4A31E2CFD1' },
  @{ Id = 'FileNemotron'; Name = 'nemotron.exe'; Source = Join-Path $payload 'nemotron.exe'; Guid = '42AB815B-7EFA-4426-8E03-BA217235190B' },
  @{ Id = 'FileFoundation'; Name = 'llambda-foundation.exe'; Source = Join-Path $payload 'llambda-foundation.exe'; Guid = '6CC386C9-D64F-4926-9802-15233C222074' },
  @{ Id = 'FileReadme'; Name = 'README.txt'; Source = Join-Path $payload 'README.txt'; Guid = '461970D4-0715-4F06-8304-DAB5D9871C2E' }
)

foreach ($file in $files) {
  if (-not (Test-Path -LiteralPath $file.Source)) {
    throw "missing MSI payload file: $($file.Source)"
  }
}

function XmlPath([string]$value) {
  return [System.Security.SecurityElement]::Escape($value)
}

$components = foreach ($file in $files) {
  $source = XmlPath $file.Source
  @"
          <Component Id="Component$($file.Id)" Guid="{$($file.Guid)}">
            <File Id="$($file.Id)" Source="$source" KeyPath="yes" />
          </Component>
"@
}

$componentRefs = foreach ($file in $files) {
  "      <ComponentRef Id=""Component$($file.Id)"" />"
}

$xml = @"
<?xml version="1.0" encoding="utf-8"?>
<Wix xmlns="http://schemas.microsoft.com/wix/2006/wi">
  <Product
    Id="*"
    Name="llambda Local Connector"
    Language="1033"
    Version="$Version"
    Manufacturer="llambda"
    UpgradeCode="{C58120EF-D684-4F81-B502-026A6F4BD6E1}">
    <Package InstallerVersion="500" Compressed="yes" InstallScope="perMachine" Description="llambda Local Connector" />
    <MajorUpgrade DowngradeErrorMessage="A newer version of llambda Local Connector is already installed." />
    <MediaTemplate EmbedCab="yes" />
    <Directory Id="TARGETDIR" Name="SourceDir">
      <Directory Id="ProgramFilesFolder">
        <Directory Id="INSTALLFOLDER" Name="llambda">
          <Directory Id="CONNECTORFOLDER" Name="local-connector">
$($components -join "`r`n")
          </Directory>
        </Directory>
      </Directory>
    </Directory>
    <Feature Id="MainFeature" Title="llambda Local Connector" Level="1">
$($componentRefs -join "`r`n")
    </Feature>
  </Product>
</Wix>
"@

[System.IO.File]::WriteAllText($wxs, $xml, [System.Text.UTF8Encoding]::new($false))
