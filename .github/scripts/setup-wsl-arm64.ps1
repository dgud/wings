# Set up WSL1 with an arm64 Ubuntu on a windows-11-arm runner and
# install a 'wsl-bash' shell wrapper for later workflow steps.
#
# The windows-11-arm runners have no nested virtualization, so WSL2 does
# not work. WSL1 does, but Vampire/setup-wsl only installs x64 Ubuntu,
# so import an arm64 rootfs ourselves.
#
# Usage (pwsh step): .github/scripts/setup-wsl-arm64.ps1 <rootfs-url>

param([Parameter(Mandatory = $true)][string]$RootfsUrl)

$ErrorActionPreference = 'Stop'

Start-Process wsl -ArgumentList '--install','--no-distribution'
$ok = $false
for ($i = 0; $i -lt 60; $i++) {
    wsl --set-default-version 1 2>&1 | Out-Null
    if ($LASTEXITCODE -eq 0) { $ok = $true; break }
    Start-Sleep -Seconds 5
}
if (-not $ok) { wsl --status; throw "WSL did not become available" }

$rootfs = Join-Path $env:RUNNER_TEMP 'ubuntu-arm64.tar.gz'
curl.exe --fail -sSL -o $rootfs $RootfsUrl
if ($LASTEXITCODE -ne 0) { throw "Downloading $RootfsUrl failed" }
New-Item -ItemType Directory -Force -Path C:\wsl | Out-Null
wsl --import Ubuntu C:\wsl\Ubuntu $rootfs --version 1
if ($LASTEXITCODE -ne 0) { throw "wsl --import failed" }
wsl --set-default Ubuntu
wsl -- uname -a

# The runner writes step scripts with CRLF line endings; strip the CRs.
Set-Content -Path C:\wsl\wsl-bash.bat -Value '@echo off' -Encoding ascii
Add-Content -Path C:\wsl\wsl-bash.bat -Value 'wsl.exe --distribution Ubuntu --user root --exec bash -c "f=$(wslpath ''%~1''); tr -d ''\r'' < $f > $f.lf; exec bash --noprofile --norc -eo pipefail $f.lf"' -Encoding ascii
Add-Content -Path $env:GITHUB_PATH -Value 'C:\wsl'
