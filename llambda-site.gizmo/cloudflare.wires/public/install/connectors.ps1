param([switch]$PrerequisitesOnly)
$ErrorActionPreference = 'Stop'
$channel = 'connectors'
$name = 'VS Code and Ollama connectors'
Write-Host "llambda.net installer channel: $name ($channel)"
Write-Host ''
Write-Host 'Prerequisite: install GHCup from https://www.haskell.org/ghcup/'
Write-Host 'Run this in a non-admin PowerShell session if ghcup is not installed:'
Write-Host @'
Set-ExecutionPolicy Bypass -Scope Process -Force;[System.Net.ServicePointManager]::SecurityProtocol = [System.Net.ServicePointManager]::SecurityProtocol -bor 3072; try { & ([ScriptBlock]::Create((Invoke-WebRequest https://www.haskell.org/ghcup/sh/bootstrap-haskell.ps1 -UseBasicParsing))) -Interactive -DisableCurl } catch { Write-Error $_ }
'@
Write-Host ''
if ($PrerequisitesOnly) { exit 0 }
Write-Host 'This llambda installer endpoint is live, but signed release artifacts are not attached to this channel yet.'
Write-Host 'The page at https://llambda.net/downloads.html will stay as the canonical installation surface as artifacts are published.'
