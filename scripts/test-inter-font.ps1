#Requires -Version 7.3
# Offline reconciliation regression: existing files, missing registry, no downloads.
$ErrorActionPreference = 'Stop'
Add-Type @'
using System;
public static class DotfilesFonts {
    public static int Activations;
    public static bool FailActivation;
    public static int AddFontResource(string path) { Activations++; return FailActivation ? 0 : 1; }
    public static string[] GetFamilies() { return Activations == 0 ? new string[0] : new[] { "Inter" }; }
    public static IntPtr SendMessageTimeout(IntPtr w, uint m, IntPtr a, IntPtr b, uint f, uint t, out IntPtr r) {
        r = IntPtr.Zero; return new IntPtr(1);
    }
}
'@
$work = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-inter-test-$([guid]::NewGuid().ToString('N'))"
$previousLocal = $env:LOCALAPPDATA
$registryPath = 'HKCU:\Software\Microsoft\Windows NT\CurrentVersion\Fonts'
$registry = [pscustomobject]@{ Values = @{} }
$registry | Add-Member -MemberType ScriptMethod -Name GetValue -Value {
    param($name, $default)
    if ($this.Values.ContainsKey($name)) { return $this.Values[$name] }
    return $default
}
$fontTestState = @{ Exists = $false; Writes = 0 }
function Test-Path {
    param($LiteralPath, $PathType)
    if ($LiteralPath -eq $registryPath) { return $fontTestState.Exists }
    Microsoft.PowerShell.Management\Test-Path @PSBoundParameters
}
function Get-Item {
    param($LiteralPath)
    if ($LiteralPath -eq $registryPath) { return $registry }
    Microsoft.PowerShell.Management\Get-Item @PSBoundParameters
}
function New-Item {
    param($Path, $ItemType, [switch]$Force)
    if ($Path -eq $registryPath) { $fontTestState.Exists = $true; return }
    Microsoft.PowerShell.Management\New-Item @PSBoundParameters
}
function Set-ItemProperty {
    param($LiteralPath, $Name, $Value)
    if ($LiteralPath -ne $registryPath) { throw "Unexpected registry write: $LiteralPath" }
    $fontTestState.Writes++
    $registry.Values[$Name] = $Value
}
function Invoke-RestMethod { throw 'Existing Inter files must not trigger a download.' }
function Invoke-WebRequest { throw 'Existing Inter files must not trigger a download.' }
try {
    $env:LOCALAPPDATA = $work
    $fontDirectory = Join-Path $work 'Microsoft\Windows\Fonts'
    New-Item -ItemType Directory -Path $fontDirectory -Force | Out-Null
    $file = Join-Path $fontDirectory 'Inter-Regular.ttf'
    [IO.File]::WriteAllText($file, 'fixture font')
    $before = [IO.File]::GetLastWriteTimeUtc($file)
    & "$PSScriptRoot\install-inter-font.ps1"
    if (-not $fontTestState.Exists -or $fontTestState.Writes -ne 1 -or
        [DotfilesFonts]::Activations -ne 1 -or $registry.Values['Inter-Regular (TrueType)'] -cne $file) {
        throw 'A file-only Inter installation was not repaired and activated.'
    }
    & "$PSScriptRoot\install-inter-font.ps1"
    if ($fontTestState.Writes -ne 1 -or [DotfilesFonts]::Activations -ne 1 -or
        [IO.File]::GetLastWriteTimeUtc($file) -ne $before) {
        throw 'An unchanged Inter installation must be a no-op.'
    }
    Write-Host 'PASS: existing Inter files repair missing registration; repeated installation is a no-op'

    $registry.Values['Inter-Regular (TrueType)'] = 'missing-font.ttf'
    & "$PSScriptRoot\install-inter-font.ps1"
    if ($registry.Values['Inter-Regular (TrueType)'] -cne $file -or $fontTestState.Writes -ne 2) {
        throw 'Stale Inter registration was not repaired.'
    }
    Write-Host 'PASS: stale font registration is repaired without replacing installed files'

    $env:LOCALAPPDATA = Join-Path $work 'system-font-only'
    try { & "$PSScriptRoot\install-inter-font.ps1" }
    finally { $env:LOCALAPPDATA = $work }
    if ($fontTestState.Writes -ne 2 -or [DotfilesFonts]::Activations -ne 2) {
        throw 'A working system-wide Inter family must be reused without downloads or registration changes.'
    }
    Write-Host 'PASS: a working Inter family outside the managed font directory is preserved'

    . "$PSScriptRoot\fonts-windows.ps1"
    [DotfilesFonts]::FailActivation = $true
    $failed = $false
    try { Register-DotfilesUserFont -Path $file -Activate } catch {
        if ($_.ToString() -notmatch 'could not activate') { throw }
        $failed = $true
    }
    if (-not $failed) { throw 'Font activation failures must propagate.' }
    Write-Host 'PASS: Windows font activation failures are explicit'
} finally {
    $env:LOCALAPPDATA = $previousLocal
    Remove-Item -LiteralPath $work -Recurse -Force
}
