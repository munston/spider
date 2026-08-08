$ErrorActionPreference = 'Stop'

$dism = Get-Process dism -ErrorAction SilentlyContinue
if ($dism) {
  Write-Error "DISM is still running, probably from the old NetFx3/WiX 3 install attempt. Windows Installer is locked until that finishes or Windows is rebooted. Do not rerun deploy while DISM is active."
  exit 1618
}

exit 0
