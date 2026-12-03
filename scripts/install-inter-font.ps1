#Requires -Version 7.3
# Reconcile Inter's files, per-user registration, and availability to running apps.
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\fonts-windows.ps1"

$fontsDir = Join-Path $env:LOCALAPPDATA 'Microsoft\Windows\Fonts'
$regular = Join-Path $fontsDir 'Inter-Regular.ttf'
if (-not (Test-Path -LiteralPath $regular -PathType Leaf)) {
    if ('Inter' -in @(Get-DotfilesFontFamily)) {
        Write-Host 'Inter font already available to Windows; preserving the existing installation.' -ForegroundColor Green
        return
    }
    Write-Host 'Downloading missing Inter fonts...' -ForegroundColor Cyan
    $release = Invoke-RestMethod 'https://api.github.com/repos/rsms/inter/releases/latest'
    $asset = $release.assets | Where-Object name -like 'Inter*.zip' | Select-Object -First 1
    if (-not $asset) { throw 'No Inter font archive found in the latest release.' }
    $work = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-inter-$([guid]::NewGuid().ToString('N'))"
    New-Item -ItemType Directory -Path $work | Out-Null
    try {
        $archive = Join-Path $work 'Inter.zip'
        Invoke-WebRequest -Uri $asset.browser_download_url -OutFile $archive
        Add-Type -AssemblyName System.IO.Compression.FileSystem
        $zip = [IO.Compression.ZipFile]::OpenRead($archive)
        try {
            $fonts = @($zip.Entries | Where-Object {
                $_.Name -like 'Inter*.ttf' -and $_.FullName -notmatch '(?i)(^|/)web/'
            })
            if (-not $fonts.Count) { throw 'No Inter TTF files found in the archive.' }
            New-Item -ItemType Directory -Path $fontsDir -Force | Out-Null
            foreach ($font in $fonts) {
                $destination = Join-Path $fontsDir $font.Name
                if (-not (Test-Path -LiteralPath $destination -PathType Leaf)) {
                    [IO.Compression.ZipFileExtensions]::ExtractToFile($font, $destination, $false)
                }
            }
        } finally { $zip.Dispose() }
    } finally { Remove-Item -LiteralPath $work -Recurse -Force }
}
if (-not (Test-Path -LiteralPath $regular -PathType Leaf)) {
    throw "Inter-Regular.ttf is still missing after installation: $fontsDir"
}

$activate = 'Inter' -notin @(Get-DotfilesFontFamily)
$changed = $false
foreach ($font in Get-ChildItem -LiteralPath $fontsDir -Filter 'Inter*.ttf' -File) {
    if (Register-DotfilesUserFont -Path $font.FullName -Activate:$activate) { $changed = $true }
}
if ($changed) { Send-DotfilesFontChange }
if ('Inter' -notin @(Get-DotfilesFontFamily)) {
    throw 'Inter files were registered, but Windows still cannot enumerate the Inter family.'
}
Write-Host $(if ($changed) { 'Inter font registration repaired and activated.' } else {
    'Inter font already installed and registered.'
}) -ForegroundColor Green
