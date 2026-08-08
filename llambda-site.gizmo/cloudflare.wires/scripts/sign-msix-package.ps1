param(
  [Parameter(Mandatory=$true)][string]$PackagePath,
  [Parameter(Mandatory=$true)][string]$SignToolPath,
  [Parameter(Mandatory=$true)][string]$PfxPath,
  [Parameter(Mandatory=$true)][string]$CerPath,
  [string]$Password = $(if ($env:LLAMBDA_MSIX_PFX_PASSWORD) { $env:LLAMBDA_MSIX_PFX_PASSWORD } else { 'llambda-local-dev' }),
  [switch]$CreateIdentity
)

$ErrorActionPreference = 'Stop'

$package = (Resolve-Path -LiteralPath $PackagePath).Path
$signtool = (Resolve-Path -LiteralPath $SignToolPath).Path
$pfx = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($PfxPath)
$cer = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($CerPath)
$securePassword = New-Object System.Security.SecureString
foreach ($char in $Password.ToCharArray()) {
  $securePassword.AppendChar($char)
}
$securePassword.MakeReadOnly()

$pfxParent = Split-Path -Parent $pfx
$cerParent = Split-Path -Parent $cer
New-Item -ItemType Directory -Force -Path $pfxParent | Out-Null
New-Item -ItemType Directory -Force -Path $cerParent | Out-Null

# Minting a new identity is deliberate, never incidental.
#
# This script used to generate a fresh self-signed certificate whenever the PFX
# was absent. The PFX lived under .msix, which site shipping strips, so a routine
# clean silently produced a new publisher identity. Packages then failed to
# install on every machine that trusted the previous one, with
# 0x800B0109 -- a trust error that looks nothing like its cause.
#
# Absence of the key is now an error unless -CreateIdentity is passed. Losing the
# key is a real event: every existing install trusts the old certificate, and a
# replacement invalidates all of them.
if (-not (Test-Path -LiteralPath $pfx) -and -not $CreateIdentity) {
  Write-Error @"
No MSIX signing identity at:
  $pfx

Refusing to mint a new one implicitly. A new certificate is a new publisher
identity: packages signed with it will not install on machines that trust the
current certificate until that certificate is imported there too.

If the key is genuinely lost or this is the first package on this machine, rerun
with -CreateIdentity. Otherwise restore the existing PFX to the path above.
"@
  exit 1
}

if (-not (Test-Path -LiteralPath $pfx)) {
  $cert = New-SelfSignedCertificate `
    -Type Custom `
    -Subject 'CN=llambda' `
    -KeyUsage DigitalSignature `
    -FriendlyName 'llambda Local Connector MSIX Signing' `
    -CertStoreLocation 'Cert:\CurrentUser\My' `
    -TextExtension @('2.5.29.37={text}1.3.6.1.5.5.7.3.3')

  Export-PfxCertificate -Cert $cert -FilePath $pfx -Password $securePassword | Out-Null
  Export-Certificate -Cert $cert -FilePath $cer | Out-Null
} elseif (-not (Test-Path -LiteralPath $cer)) {
  $loaded = [System.Security.Cryptography.X509Certificates.X509Certificate2]::new(
    $pfx,
    $Password,
    [System.Security.Cryptography.X509Certificates.X509KeyStorageFlags]::DefaultKeySet
  )
  [System.IO.File]::WriteAllBytes(
    $cer,
    $loaded.Export([System.Security.Cryptography.X509Certificates.X509ContentType]::Cert)
  )
}

# Trust the development certificate for the current Windows user so SignTool verification
# and Add-AppxPackage can validate the self-signed package without machine-wide changes.
& certutil.exe -user -addstore TrustedPeople $cer | Out-Null
if ($LASTEXITCODE -ne 0) {
  exit $LASTEXITCODE
}
& certutil.exe -user -addstore Root $cer | Out-Null
if ($LASTEXITCODE -ne 0) {
  exit $LASTEXITCODE
}

& $signtool sign /fd SHA256 /f $pfx /p $Password $package
if ($LASTEXITCODE -ne 0) {
  exit $LASTEXITCODE
}
