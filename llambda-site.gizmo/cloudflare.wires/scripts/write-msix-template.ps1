param(
  [Parameter(Mandatory=$true)][string]$TemplatePath,
  [Parameter(Mandatory=$true)][string]$InstallerPath,
  [Parameter(Mandatory=$true)][string]$PackagePath,
  [Parameter(Mandatory=$true)][string]$PayloadDir
)

$ErrorActionPreference = 'Stop'

function Escape-Xml([string]$Value) {
  return [System.Security.SecurityElement]::Escape($Value)
}

$templateDir = Split-Path -Parent $TemplatePath
if ($templateDir -and -not (Test-Path -LiteralPath $templateDir)) {
  New-Item -ItemType Directory -Force -Path $templateDir | Out-Null
}

$installer = (Resolve-Path -LiteralPath $InstallerPath).Path
$package = [System.IO.Path]::GetFullPath($PackagePath)
$payload = (Resolve-Path -LiteralPath $PayloadDir).Path
$publisher = 'CN=llambda'

$xml = @"
<?xml version="1.0" encoding="utf-8"?>
<MsixPackagingToolTemplate
  xmlns="http://schemas.microsoft.com/appx/msixpackagingtool/template/2018"
  xmlns:mptv2="http://schemas.microsoft.com/msix/msixpackagingtool/template/1904">
  <Installer Path="$(Escape-Xml $installer)" Arguments="" InstallLocation="$(Escape-Xml $payload)" />
  <SaveLocation PackagePath="$(Escape-Xml $package)" />
  <PackageInformation
    PackageName="llambda-local-connector"
    PackageDisplayName="llambda Local Connector"
    PublisherName="$(Escape-Xml $publisher)"
    PublisherDisplayName="llambda"
    Version="0.1.0.0" />
  <Settings
    AllowPromptForPassword="false"
    EnforceMicrosoftStoreVersioningRequirements="false"
    GenerateCommandLineFile="false" />
</MsixPackagingToolTemplate>
"@

Set-Content -LiteralPath $TemplatePath -Value $xml -Encoding UTF8
