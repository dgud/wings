# Windows-side dependencies for the Erlang/OTP arm64 build:
# OpenSSL (static, checksum verified) and wxWidgets (static, WebView2).
# Recipe follows erlang/otp .github/workflows/reusable-build-windows.yaml.
#
# The versions live in this file on purpose: the OTP cache key hashes it,
# so changing any of them rebuilds OTP.
#
# Usage (pwsh step, workspace as cwd): .github/scripts/build-otp-win-arm64-deps.ps1

$ErrorActionPreference = 'Stop'
$ProgressPreference = 'SilentlyContinue'

$OpenSSLVersion = '3.5.9'
$OpenSSLInstaller = 'Win64ARMOpenSSL'
# Published by https://github.com/slproweb/opensslhashes
$OpenSSLSha256 = '9c22cbd16c9f3238e4a0a7cad93c4d4e796f2f778193ef462f7ef70a4b52d31d'
$WxVersion = '3.2.6'
$WebView2Version = '1.0.705.50'

## OpenSSL -> C:\OpenSSL-Win64
$file = "$OpenSSLInstaller-$($OpenSSLVersion.Replace('.', '_')).exe"
$installer = Join-Path $env:RUNNER_TEMP $file
Invoke-WebRequest "https://slproweb.com/download/$file" -OutFile $installer
$actualHash = (Get-FileHash $installer -Algorithm SHA256).Hash.ToLowerInvariant()
if ($actualHash -ne $OpenSSLSha256) {
    throw "Unexpected OpenSSL installer hash: $actualHash"
}
$arguments = @('/VERYSILENT', '/SUPPRESSMSGBOXES', '/NORESTART', '/SP-', '/DIR=C:\OpenSSL-Win64')
$process = Start-Process $installer -ArgumentList $arguments -Wait -PassThru
if ($process.ExitCode -ne 0) {
    throw "OpenSSL installer failed with exit code $($process.ExitCode)"
}
$installedVersion = & C:\OpenSSL-Win64\bin\openssl.exe version
if ($installedVersion -notmatch "^OpenSSL $([regex]::Escape($OpenSSLVersion)) ") {
    throw "Unexpected OpenSSL version: $installedVersion"
}

## wxWidgets -> .\wxWidgets (the zip has no top-level directory)
$zip = Join-Path $env:RUNNER_TEMP "wxWidgets-$WxVersion.zip"
curl.exe --fail -sSL -o $zip "https://github.com/wxWidgets/wxWidgets/releases/download/v$WxVersion/wxWidgets-$WxVersion.zip"
if ($LASTEXITCODE -ne 0) { throw "Downloading wxWidgets failed" }
New-Item -ItemType Directory -Force -Path wxWidgets | Out-Null
tar.exe -xf $zip -C wxWidgets
if ($LASTEXITCODE -ne 0) { throw "Extracting wxWidgets failed" }

$setupH = 'wxWidgets\include\wx\msw\setup.h'
$text = Get-Content -Raw $setupH
$text = $text -replace 'wxUSE_POSTSCRIPT +0', 'wxUSE_POSTSCRIPT 1'
$text = $text -replace 'wxUSE_WEBVIEW_EDGE +0', 'wxUSE_WEBVIEW_EDGE 1'
Set-Content -NoNewline -Path $setupH -Value $text

Push-Location wxWidgets\3rdparty
nuget install Microsoft.Web.WebView2 -Version $WebView2Version -Source https://api.nuget.org/v3/index.json
if ($LASTEXITCODE -ne 0) { throw "nuget install WebView2 failed" }
Rename-Item "Microsoft.Web.WebView2.$WebView2Version" webview2
Pop-Location

$vswhere = "${env:ProgramFiles(x86)}\Microsoft Visual Studio\Installer\vswhere.exe"
$vs = & $vswhere -latest -property installationPath
$vcvarsall = Join-Path $vs 'VC\Auxiliary\Build\vcvarsall.bat'
Push-Location wxWidgets\build\msw
cmd.exe /c "call `"$vcvarsall`" arm64 && nmake TARGET_CPU=ARM64 BUILD=release SHARED=0 -f makefile.vc"
if ($LASTEXITCODE -ne 0) { throw "wxWidgets build failed" }
Pop-Location
