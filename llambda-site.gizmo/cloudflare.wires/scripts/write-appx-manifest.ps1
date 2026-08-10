param(
  [Parameter(Mandatory=$true)][string]$PayloadDir,
  [string]$Version = '0.1.0.0',
  # Directory that holds the hand-authored package marks. No drawing / path-fill
  # generation is performed; package assets are copied from these files only.
  [string]$LogoSourceDir = ''
)

$ErrorActionPreference = 'Stop'

$payload = (Resolve-Path -LiteralPath $PayloadDir).Path
$assets = Join-Path $payload 'Assets'
New-Item -ItemType Directory -Force -Path $assets | Out-Null

if ([string]::IsNullOrWhiteSpace($LogoSourceDir)) {
  # Prefer the canonical GIZMOS-root originals the product owns.
  if (Test-Path -LiteralPath 'C:\GIZMOS\Square150x150Logo.png') {
    $LogoSourceDir = 'C:\GIZMOS'
  } else {
    # scripts/ -> cloudflare.wires -> llambda-site.gizmo -> llambda.gizmos -> GIZMOS
    $LogoSourceDir = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..\..\..\..')).Path
  }
}

$logo44Source = Join-Path $LogoSourceDir 'Square44x44Logo.png'
$logo150Source = Join-Path $LogoSourceDir 'Square150x150Logo.png'
foreach ($source in @($logo44Source, $logo150Source)) {
  if (-not (Test-Path -LiteralPath $source)) {
    throw "MSIX logo original missing: $source (no procedural fallback)"
  }
}

# Copy only — never synthesise logos. StoreLogo reuses the 44px mark (same
# original bytes) so there is no resize / System.Drawing path left.
Copy-Item -LiteralPath $logo44Source -Destination (Join-Path $assets 'Square44x44Logo.png') -Force
Copy-Item -LiteralPath $logo150Source -Destination (Join-Path $assets 'Square150x150Logo.png') -Force
Copy-Item -LiteralPath $logo44Source -Destination (Join-Path $assets 'StoreLogo.png') -Force

$manifest = @"
<?xml version="1.0" encoding="utf-8"?>
<Package
  xmlns="http://schemas.microsoft.com/appx/manifest/foundation/windows10"
  xmlns:uap="http://schemas.microsoft.com/appx/manifest/uap/windows10"
  xmlns:rescap="http://schemas.microsoft.com/appx/manifest/foundation/windows10/restrictedcapabilities"
  IgnorableNamespaces="uap rescap">
  <Identity
    Name="llambda.localconnector"
    Publisher="CN=llambda"
    Version="$Version"
    ProcessorArchitecture="x64" />
  <Properties>
    <DisplayName>llambda Local Connector</DisplayName>
    <PublisherDisplayName>llambda</PublisherDisplayName>
    <Logo>Assets\StoreLogo.png</Logo>
  </Properties>
  <Dependencies>
    <TargetDeviceFamily Name="Windows.Desktop" MinVersion="10.0.17763.0" MaxVersionTested="10.0.22621.0" />
  </Dependencies>
  <Resources>
    <Resource Language="en-us" />
  </Resources>
  <Applications>
    <Application Id="llambdaLocalConnector" Executable="llambda-local-connector.exe" EntryPoint="Windows.FullTrustApplication">
      <uap:VisualElements
        DisplayName="llambda Local Connector"
        Description="Windows localhost bridge for llambda-agent provider routing"
        BackgroundColor="transparent"
        Square44x44Logo="Assets\Square44x44Logo.png"
        Square150x150Logo="Assets\Square150x150Logo.png" />
    </Application>
  </Applications>
  <Capabilities>
    <rescap:Capability Name="runFullTrust" />
    <!-- The connector watches the user's Downloads folder for patch envelopes.
         A packaged app reads outside its own container only with this granted,
         and without it the watcher thread dies on the first directory listing:
         the listener still answers and the console still prompts, so an install
         that cannot see a downloaded patch looks exactly like one that can. -->
    <rescap:Capability Name="broadFileSystemAccess" />
  </Capabilities>
</Package>
"@

Set-Content -LiteralPath (Join-Path $payload 'AppxManifest.xml') -Value $manifest -Encoding UTF8
