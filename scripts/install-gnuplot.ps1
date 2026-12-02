# The WinGet Gnuplot package declares machine scope and can request elevation.
param(
    [string]$Version,
    [switch]$AllowElevation
)

$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\windows-architecture.ps1"

function Add-GnuplotPath {
    # WinGet's machine-scoped installer does not always register its bin directory.
    $bin = Join-Path $env:ProgramFiles 'gnuplot\bin'
    if (Test-Path (Join-Path $bin 'gnuplot.exe')) {
        $userPath = [Environment]::GetEnvironmentVariable('PATH', 'User')
        if (($userPath -split ';') -notcontains $bin) {
            [Environment]::SetEnvironmentVariable('PATH', "$userPath;$bin", 'User')
        }
        if (($env:PATH -split ';') -notcontains $bin) { $env:PATH = "$env:PATH;$bin" }
    }
}

Add-GnuplotPath
$command = Get-Command gnuplot -ErrorAction SilentlyContinue
if ($command) {
    $versionOutput = & $command --version
    if ($LASTEXITCODE -ne 0) { throw 'Installed Gnuplot failed its version check.' }
    Write-Host "Already satisfied: $versionOutput. Existing version preserved; no upgrade requested."
    return
}
if (-not $AllowElevation) {
    throw 'Gnuplot is missing and machine-wide installation is disabled. Provision it beforehand or allow elevation if permitted.'
}

$versionArguments = if ($Version) { @('--version', $Version) } else { @() }
Write-Host "Installing Gnuplot through WinGet (machine scope; elevation expected)."
$architecture = Get-DotfilesWingetArchitecture -Id 'gnuplot.gnuplot'
& winget install --id gnuplot.gnuplot @versionArguments --source winget --exact `
    --architecture $architecture --scope machine --no-upgrade --accept-source-agreements --accept-package-agreements
if ($LASTEXITCODE -notin @(0, -1978335135)) {
    throw "Gnuplot installation failed or was cancelled (exit $LASTEXITCODE). No retry will be attempted."
}

$env:PATH = [Environment]::GetEnvironmentVariable('PATH', 'Machine') + ';' +
    [Environment]::GetEnvironmentVariable('PATH', 'User')
Add-GnuplotPath
& gnuplot --version
if ($LASTEXITCODE -ne 0) { throw 'Gnuplot failed verification after installation.' }
