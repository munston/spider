param(
  [Parameter(Mandatory=$true)][string]$PayloadDir,
  [string]$Version = '0.1.0.0'
)

$ErrorActionPreference = 'Stop'

$payload = (Resolve-Path -LiteralPath $PayloadDir).Path
$assets = Join-Path $payload 'Assets'
New-Item -ItemType Directory -Force -Path $assets | Out-Null

Add-Type -AssemblyName System.Drawing

function Write-Logo {
  param(
    [Parameter(Mandatory=$true)][string]$Path,
    [Parameter(Mandatory=$true)][int]$Size
  )

  $bitmap = New-Object System.Drawing.Bitmap $Size, $Size
  $graphics = [System.Drawing.Graphics]::FromImage($bitmap)
  $graphics.Clear([System.Drawing.Color]::FromArgb(21, 94, 239))
  $fontSize = [Math]::Max(10, [int]($Size / 4))
  $font = New-Object System.Drawing.Font 'Segoe UI', $fontSize, ([System.Drawing.FontStyle]::Bold)
  $brush = [System.Drawing.Brushes]::White
  $format = New-Object System.Drawing.StringFormat
  $format.Alignment = [System.Drawing.StringAlignment]::Center
  $format.LineAlignment = [System.Drawing.StringAlignment]::Center
  $rect = New-Object System.Drawing.RectangleF 0, 0, $Size, $Size
  $graphics.DrawString('ll', $font, $brush, $rect, $format)
  $bitmap.Save($Path, [System.Drawing.Imaging.ImageFormat]::Png)
  $graphics.Dispose()
  $bitmap.Dispose()
  $font.Dispose()
}

Write-Logo -Path (Join-Path $assets 'Square44x44Logo.png') -Size 44
Write-Logo -Path (Join-Path $assets 'Square150x150Logo.png') -Size 150
Write-Logo -Path (Join-Path $assets 'StoreLogo.png') -Size 50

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
