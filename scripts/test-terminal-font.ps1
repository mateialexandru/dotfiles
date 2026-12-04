#Requires -Version 7.3
# Offline terminal font reconciliation tests; no real registration or downloads.
$ErrorActionPreference = 'Stop'
Add-Type @'
using System;
public static class DotfilesFonts {
    public static int Activations, Broadcasts;
    public static bool Available, FailActivation;
    public static int AddFontResource(string path) {
        Activations++;
        if (FailActivation) return 0;
        Available = true; return 1;
    }
    public static string[] GetFamilies() {
        return Available ? new[] { "Cascadia Code NF" } : new[] { "CaskaydiaCove NF" };
    }
    public static IntPtr SendMessageTimeout(IntPtr w, uint m, IntPtr a, IntPtr b, uint f, uint t, out IntPtr r) {
        Broadcasts++; r = IntPtr.Zero; return new IntPtr(1);
    }
}
'@
$work = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-terminal-test-$([guid]::NewGuid().ToString('N'))"
$previousLocal = $env:LOCALAPPDATA
$registryPath = 'HKCU:\Software\Microsoft\Windows NT\CurrentVersion\Fonts'
$registry = [pscustomobject]@{ Values = @{} }
$registry | Add-Member -MemberType ScriptMethod -Name GetValue -Value {
    param($name, $default)
    if ($this.Values.ContainsKey($name)) { return $this.Values[$name] }
    return $default
}
$state = @{ Writes = 0; Downloads = 0; BadHash = $false }
function Test-Path {
    param($LiteralPath, $PathType)
    if ($LiteralPath -eq $registryPath) { return $true }
    Microsoft.PowerShell.Management\Test-Path @PSBoundParameters
}
function Get-Item {
    param($LiteralPath)
    if ($LiteralPath -eq $registryPath) { return $registry }
    Microsoft.PowerShell.Management\Get-Item @PSBoundParameters
}
function Set-ItemProperty {
    param($LiteralPath, $Name, $Value)
    if ($LiteralPath -ne $registryPath) { throw "Unexpected registry write: $LiteralPath" }
    $state.Writes++
    $registry.Values[$Name] = $Value
}
function Invoke-WebRequest {
    param($Uri, $OutFile)
    if ($Uri -ne 'https://github.com/microsoft/cascadia-code/releases/download/v2407.24/CascadiaCode-2407.24.zip') {
        throw "Unexpected font source: $Uri"
    }
    $state.Downloads++
    Copy-Item -LiteralPath $fixture -Destination $OutFile
}
function Get-FileHash {
    param($LiteralPath, $Algorithm)
    if ($Algorithm -ne 'SHA256' -or -not (Test-Path -LiteralPath $LiteralPath)) {
        throw 'Expected SHA256 validation of the downloaded archive.'
    }
    @{ Hash = $(if ($state.BadHash) { 'invalid' } else {
        'E67A68EE3386DB63F48B9054BD196EA752BC6A4EBB4DF35ADCE6733DA50C8474'
    }) }
}
function Assert-FontFailure {
    param([string]$Pattern)
    try { & "$PSScriptRoot\install-terminal-font.ps1" } catch {
        if ($_.ToString() -notmatch $Pattern) { throw }
        return
    }
    throw "Expected font installation to fail: $Pattern"
}
try {
    New-Item -ItemType Directory -Path $work | Out-Null
    $env:LOCALAPPDATA = $work
    $fontDirectory = Join-Path $work 'Microsoft\Windows\Fonts'
    $fixture = Join-Path $work 'fixture.zip'
    $names = @('CascadiaCodeNF-Regular.ttf', 'CascadiaCodeNF-Bold.ttf',
        'CascadiaCodeNF-Italic.ttf', 'CascadiaCodeNF-BoldItalic.ttf')
    $zip = [IO.Compression.ZipFile]::Open($fixture, [IO.Compression.ZipArchiveMode]::Create)
    try {
        foreach ($name in $names + @('Other.ttf')) {
            $writer = [IO.StreamWriter]::new($zip.CreateEntry("ttf/static/$name").Open())
            try { $writer.Write('fixture font') } finally { $writer.Dispose() }
        }
    } finally { $zip.Dispose() }

    $state.BadHash = $true
    Assert-FontFailure 'checksum mismatch'
    if (Test-Path -LiteralPath $fontDirectory) { throw 'Unverified fonts must not be extracted.' }
    $state.BadHash = $false
    & "$PSScriptRoot\install-terminal-font.ps1"
    if (@(Get-ChildItem -LiteralPath $fontDirectory -File).Count -ne 4 -or
        $state.Writes -ne 4 -or [DotfilesFonts]::Activations -ne 4 -or [DotfilesFonts]::Broadcasts -ne 1) {
        throw 'Missing exact Terminal family was not installed with all four faces.'
    }
    Write-Host 'PASS: checksum verified; exact Terminal family installed despite CaskaydiaCove being present'

    $before = @(Get-ChildItem -LiteralPath $fontDirectory -File | ForEach-Object LastWriteTimeUtc)
    $downloads = $state.Downloads
    & "$PSScriptRoot\install-terminal-font.ps1"
    if ($state.Downloads -ne $downloads -or $state.Writes -ne 4 -or
        [DotfilesFonts]::Activations -ne 4 -or [DotfilesFonts]::Broadcasts -ne 1 -or
        (Compare-Object $before @(Get-ChildItem -LiteralPath $fontDirectory -File | ForEach-Object LastWriteTimeUtc))) {
        throw 'Unchanged installation must be a no-op.'
    }
    Write-Host 'PASS: unchanged installation does not download, rewrite, reactivate, or broadcast'

    $registry.Values.Clear()
    [DotfilesFonts]::Available = $false
    & "$PSScriptRoot\install-terminal-font.ps1"
    if ($state.Downloads -ne $downloads -or $state.Writes -ne 8 -or [DotfilesFonts]::Activations -ne 8) {
        throw 'Existing files must repair missing registration and activation without a download.'
    }
    $registry.Values['CascadiaCodeNF-Regular (TrueType)'] = 'stale.ttf'
    & "$PSScriptRoot\install-terminal-font.ps1"
    if ($state.Downloads -ne $downloads -or $state.Writes -ne 9 -or
        $registry.Values['CascadiaCodeNF-Regular (TrueType)'] -cne (Join-Path $fontDirectory $names[0])) {
        throw 'Stale registration was not repaired.'
    }
    Write-Host 'PASS: missing and stale registration repaired without downloads'

    Remove-Item -LiteralPath (Join-Path $fontDirectory $names[3])
    $loaded = [IO.File]::OpenRead((Join-Path $fontDirectory $names[0]))
    $activations = [DotfilesFonts]::Activations
    $broadcasts = [DotfilesFonts]::Broadcasts
    try { & "$PSScriptRoot\install-terminal-font.ps1" } finally { $loaded.Dispose() }
    if ($state.Downloads -ne ($downloads + 1) -or
        [DotfilesFonts]::Activations -ne ($activations + 1) -or
        [DotfilesFonts]::Broadcasts -ne ($broadcasts + 1) -or
        @(Get-ChildItem -LiteralPath $fontDirectory -File).Count -ne 4) {
        throw 'A missing face must be restored without overwriting existing loaded fonts.'
    }
    Write-Host 'PASS: partially missing installation restored without overwriting loaded fonts'

    $env:LOCALAPPDATA = Join-Path $work 'external-font'
    $downloads = $state.Downloads
    $writes = $state.Writes
    & "$PSScriptRoot\install-terminal-font.ps1"
    if ($state.Downloads -ne $downloads -or $state.Writes -ne $writes) {
        throw 'An existing external family must be preserved.'
    }
    $env:LOCALAPPDATA = $work
    [DotfilesFonts]::Available = $false
    [DotfilesFonts]::FailActivation = $true
    Assert-FontFailure 'could not activate'
    Write-Host 'PASS: existing external family reused; activation failure propagates'
} finally {
    $env:LOCALAPPDATA = $previousLocal
    Remove-Item -LiteralPath $work -Recurse -Force
}
