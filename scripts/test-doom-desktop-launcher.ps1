#Requires -Version 7.3
param([string]$LauncherPath = (Join-Path $PSScriptRoot '..\tools\doom-launcher\target\debug\doom-launcher.exe'))

$ErrorActionPreference = 'Stop'
if (-not (Test-Path -LiteralPath $LauncherPath -PathType Leaf)) {
    throw 'Build tools\doom-launcher with cargo build before running this test.'
}
$fixture = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-desktop-$([guid]::NewGuid().ToString('N'))"
$process = $null
try {
    $stream = [IO.File]::OpenRead($LauncherPath)
    $reader = [IO.BinaryReader]::new($stream)
    try {
        $stream.Position = 0x3c
        $header = $reader.ReadInt32()
        $stream.Position = $header + 92
        if ($reader.ReadUInt16() -ne 2) { throw 'Desktop launcher is not a Windows GUI executable.' }
    } finally { $reader.Dispose() }

    [void][IO.Directory]::CreateDirectory($fixture)
    $scriptPath = Join-Path $fixture 'launcher with spaces.ps1'
    $resultPath = Join-Path $fixture 'result.json'
    Set-Content -LiteralPath $scriptPath @'
param([switch]$DoomClient, [switch]$NoErrorDialog)
$ErrorActionPreference = 'Stop'
Add-Type @"
using System;
using System.Runtime.InteropServices;
public static class DesktopConsoleProbe {
    [DllImport("kernel32.dll")] public static extern IntPtr GetConsoleWindow();
}
"@
[pscustomobject]@{
    Console = [DesktopConsoleProbe]::GetConsoleWindow().ToInt64()
    DoomClient = [bool]$DoomClient
    NoErrorDialog = [bool]$NoErrorDialog
    Files = @($args)
} | ConvertTo-Json | Set-Content -LiteralPath $env:DOTFILES_DESKTOP_TEST_RESULT
'@
    $files = @('C:\space path\', 'say "hi"', 'C:\name&other\file.txt')
    $start = [Diagnostics.ProcessStartInfo]::new([IO.Path]::GetFullPath($LauncherPath))
    $start.UseShellExecute = $false
    foreach ($argument in (@((Join-Path $PSHOME 'pwsh.exe'), $scriptPath) + $files)) {
        $start.ArgumentList.Add($argument)
    }
    $start.Environment['DOTFILES_DESKTOP_TEST_RESULT'] = $resultPath
    $process = [Diagnostics.Process]::Start($start)
    if (-not $process.WaitForExit(30000)) {
        Stop-Process -Id $process.Id -Force
        throw 'Desktop launcher fixture timed out.'
    }
    if ($process.ExitCode -ne 0) { throw "Desktop launcher failed (exit $($process.ExitCode))." }
    $result = Get-Content -LiteralPath $resultPath -Raw | ConvertFrom-Json
    if ($result.Console -ne 0 -or -not $result.DoomClient -or -not $result.NoErrorDialog) {
        throw 'The fallback allocated a console or lost its daemon/dialog options.'
    }
    if ($result.Files.Count -ne $files.Count -or (Compare-Object $result.Files $files -CaseSensitive)) {
        throw 'The native GUI launcher changed literal file arguments.'
    }
    Write-Host 'PASS: native GUI fallback creates no PowerShell console, forwards file arguments and delegates one error dialog'
} finally {
    if ($process) { $process.Dispose() }
    if (Test-Path -LiteralPath $fixture) { Remove-Item -LiteralPath $fixture -Recurse -Force }
}
