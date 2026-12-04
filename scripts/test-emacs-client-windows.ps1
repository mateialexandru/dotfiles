#Requires -Version 7.3
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\emacs-windows.ps1"
$runtime = Get-DotfilesEmacsRuntime
$serverFile = [IO.Path]::GetTempFileName()
$previousAlternate = $env:ALTERNATE_EDITOR
try {
    $env:ALTERNATE_EDITOR = 'dotfiles-test-must-not-launch-an-editor'
    if (Test-DotfilesDoomServer -ClientPath $runtime.Client -ServerFile $serverFile -TimeoutMilliseconds 5000) {
        throw 'An unavailable server was reported as ready.'
    }
    $failure = $null
    try {
        Invoke-DotfilesDoomClient -ClientPath $runtime.Client -ServerFile $serverFile -TimeoutMilliseconds 5000
    } catch { $failure = $_ }
    if (-not $failure -or $failure.Exception.Message -notmatch 'Doom client failed') {
        throw 'A required unavailable client did not surface its real failure.'
    }
    if ($env:ALTERNATE_EDITOR -ne 'dotfiles-test-must-not-launch-an-editor') {
        throw 'The client probe changed its caller environment.'
    }
    Write-Host 'PASS: unavailable Emacs stays unavailable, reports real failures and never uses an alternate editor'
} finally {
    $env:ALTERNATE_EDITOR = $previousAlternate
    Remove-Item -LiteralPath $serverFile -Force
}
