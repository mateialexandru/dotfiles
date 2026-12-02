#Requires -Version 7.3
# Installs the same C# language server that powers VS Code.
param(
    [string]$Version = '5.0.0-1.25277.114',
    [switch]$Reinstall
)

$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\windows-architecture.ps1"
$rid = 'win-' + (Get-DotfilesWindowsArchitecture)
$installDir = Join-Path $env:LOCALAPPDATA 'roslyn-lsp'
$dllName = 'Microsoft.CodeAnalysis.LanguageServer.dll'
$depsName = 'Microsoft.CodeAnalysis.LanguageServer.deps.json'
$targetDll = Join-Path $installDir $dllName

function Test-RoslynArchitecture {
    param([string]$Directory)
    $deps = Join-Path $Directory $depsName
    if (-not (Test-Path -LiteralPath $deps)) { return $false }
    $manifest = Get-Content -LiteralPath $deps -Raw | ConvertFrom-Json
    return ([string]$manifest.runtimeTarget.name).EndsWith("/$rid", [StringComparison]::OrdinalIgnoreCase)
}

if ((Test-Path -LiteralPath $targetDll) -and -not $Reinstall) {
    if (-not (Test-RoslynArchitecture $installDir)) {
        throw "Existing Roslyn is not verified for $rid. Run scripts\install-roslyn-lsp.ps1 -Reinstall to replace it explicitly."
    }
    Write-Host "Roslyn LSP already installed for $rid at $targetDll (not upgrading)." -ForegroundColor Green
    return
}

$nugetUrl = "https://www.nuget.org/api/v2/package/Microsoft.CodeAnalysis.LanguageServer.$rid/$Version"
$staging = Join-Path $env:LOCALAPPDATA ("roslyn-lsp-staging-" + [guid]::NewGuid().ToString('N'))
$backup = "$staging.previous"
$tempZip = Join-Path $staging 'package.zip'
$extract = Join-Path $staging 'package'

Write-Host "Installing Microsoft.CodeAnalysis.LanguageServer v$Version ($rid)..." -ForegroundColor Cyan
New-Item -ItemType Directory -Path $staging | Out-Null
try {
    Invoke-WebRequest -Uri $nugetUrl -OutFile $tempZip -UseBasicParsing
    Expand-Archive -LiteralPath $tempZip -DestinationPath $extract
    $foundDll = @(Get-ChildItem -LiteralPath $extract -Recurse -Filter $dllName -File |
        Where-Object { Test-RoslynArchitecture $_.DirectoryName })
    if ($foundDll.Count -ne 1) {
        throw "The downloaded package does not contain one verified $rid Roslyn server. Existing installation was preserved."
    }

    if (Test-Path -LiteralPath $installDir) {
        Move-Item -LiteralPath $installDir -Destination $backup
    }
    try {
        Move-Item -LiteralPath $foundDll[0].DirectoryName -Destination $installDir
    } catch {
        if (Test-Path -LiteralPath $backup) {
            Move-Item -LiteralPath $backup -Destination $installDir
        }
        throw
    }
    if (Test-Path -LiteralPath $backup) {
        Remove-Item -LiteralPath $backup -Recurse -Force
    }
    Write-Host "Installed Roslyn LSP for $rid at $targetDll" -ForegroundColor Green
} finally {
    Remove-Item -LiteralPath $staging -Recurse -Force
}
