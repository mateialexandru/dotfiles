#Requires -Version 7.3
# Reconcile the exact family requested by Windows Terminal, not CaskaydiaCove NF.
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\fonts-windows.ps1"

$family = 'Cascadia Code NF'
$fontsDir = Join-Path $env:LOCALAPPDATA 'Microsoft\Windows\Fonts'
$files = @('CascadiaCodeNF-Regular.ttf', 'CascadiaCodeNF-Bold.ttf',
    'CascadiaCodeNF-Italic.ttf', 'CascadiaCodeNF-BoldItalic.ttf')
$missing = @($files | Where-Object {
    -not (Test-Path -LiteralPath (Join-Path $fontsDir $_) -PathType Leaf)
})
if ($missing.Count -eq $files.Count -and $family -in @(Get-DotfilesFontFamily)) {
    Write-Host "$family already available to Windows; preserving the existing installation." -ForegroundColor Green
    return
}
if ($missing.Count) {
    $version = '2407.24'
    $hash = 'E67A68EE3386DB63F48B9054BD196EA752BC6A4EBB4DF35ADCE6733DA50C8474'
    $url = "https://github.com/microsoft/cascadia-code/releases/download/v$version/CascadiaCode-$version.zip"
    Write-Host "Downloading missing $family fonts from $url ..." -ForegroundColor Cyan
    $work = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-terminal-font-$([guid]::NewGuid().ToString('N'))"
    New-Item -ItemType Directory -Path $work | Out-Null
    try {
        $archive = Join-Path $work 'CascadiaCode.zip'
        Invoke-WebRequest -Uri $url -OutFile $archive
        if ((Get-FileHash -LiteralPath $archive -Algorithm SHA256).Hash -ne $hash) {
            throw 'Cascadia Code archive checksum mismatch; refusing to install fonts.'
        }
        Add-Type -AssemblyName System.IO.Compression.FileSystem
        $zip = [IO.Compression.ZipFile]::OpenRead($archive)
        try {
            foreach ($file in $missing) {
                if (-not $zip.GetEntry("ttf/static/$file")) {
                    throw "Required Cascadia Code font is missing from the archive: $file"
                }
            }
            New-Item -ItemType Directory -Path $fontsDir -Force | Out-Null
            foreach ($file in $missing) {
                [IO.Compression.ZipFileExtensions]::ExtractToFile(
                    $zip.GetEntry("ttf/static/$file"), (Join-Path $fontsDir $file), $false)
            }
        } finally { $zip.Dispose() }
    } finally { Remove-Item -LiteralPath $work -Recurse -Force }
}

$activate = $family -notin @(Get-DotfilesFontFamily)
$changed = $false
foreach ($file in $files) {
    if (Register-DotfilesUserFont -Path (Join-Path $fontsDir $file) -Activate:($activate -or $file -in $missing)) {
        $changed = $true
    }
}
if ($changed) { Send-DotfilesFontChange }
if ($family -notin @(Get-DotfilesFontFamily)) {
    throw "$family files were registered, but Windows still cannot enumerate the family."
}
Write-Host $(if ($changed) { "$family registration repaired and activated." } else {
    "$family already installed and registered."
}) -ForegroundColor Green
