param(
  [Parameter(Mandatory=$true)][string]$TemplatePath,
  [int]$TimeoutSeconds = 1800
)

$ErrorActionPreference = 'Stop'

$template = (Resolve-Path -LiteralPath $TemplatePath).Path
Write-Host "Starting MSIX Packaging Tool. First run may install the MSIX Packaging Tool driver through DISM."
Write-Host "Waiting up to $TimeoutSeconds seconds for package creation."
$process = Start-Process -FilePath 'MsixPackagingTool.exe' -ArgumentList @('create-package', '--template', $template, '-v') -PassThru -NoNewWindow

if (-not $process.WaitForExit($TimeoutSeconds * 1000)) {
  try {
    Stop-Process -Id $process.Id -Force -ErrorAction SilentlyContinue
  } catch {
  }
  Write-Error "MsixPackagingTool.exe did not finish within $TimeoutSeconds seconds. It is likely blocked while installing or using the MSIX Packaging Tool driver. Install/repair the MSIX Packaging Tool driver separately, or use the Windows SDK MakeAppx.exe packaging path for this known-file payload."
  exit 124
}

exit $process.ExitCode
