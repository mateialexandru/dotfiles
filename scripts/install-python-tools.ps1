# Reuse working global tools regardless of their package manager.
param(
    [Alias('AllowUvDownloads')]
    [switch]$AllowPyrightDownloads,
    [switch]$AllowRuffDownloads,
    [string]$PyrightVersion,
    [string]$RuffVersion
)

$ErrorActionPreference = 'Stop'

foreach ($tool in @('pyright', 'ruff')) {
    $command = Get-Command $tool -ErrorAction SilentlyContinue
    if ($command) {
        $versionOutput = & $command --version
        if ($LASTEXITCODE -ne 0) {
            throw "$tool is installed but its version check failed; repair it before continuing."
        }
        Write-Host "Already satisfied: $versionOutput ($($command.Source))"
        continue
    }

    if ($tool -eq 'ruff') {
        $ruffArguments = @{ AllowDownloads = $AllowRuffDownloads }
        if ($RuffVersion) { $ruffArguments.Version = $RuffVersion }
        & "$PSScriptRoot\install-ruff-windows.ps1" @ruffArguments
        continue
    }

    $version = $PyrightVersion
    if (-not $AllowPyrightDownloads) {
        throw "$tool is missing and npm downloads are disabled. Provision it beforehand or use -AllowPyrightDownloads if permitted. Do not override an organizational block."
    }
    if ($version -and $version -notmatch '^\d+\.\d+\.\d+$') { throw "Invalid ${tool}Version: $version. Expected major.minor.patch." }
    $package = if ($version) { "$tool@$version" } else { $tool }
    & npm install --global $package
    if ($LASTEXITCODE -ne 0) {
        throw "npm installation of $tool failed or was blocked. No retry or alternate source will be attempted."
    }
    & $tool --version
    if ($LASTEXITCODE -ne 0) { throw "$tool failed verification after installation." }
}
