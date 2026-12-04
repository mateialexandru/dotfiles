#Requires -Version 7.3
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\install-emacs-taskbar.ps1"
$nativePinCommand = ${function:Invoke-DotfilesTaskbarPinCommand}

$fixture = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-pin-first-$([guid]::NewGuid().ToString('N'))"
$receipt = Join-Path $fixture 'position.json'
$doom = 'Appid: Dotfiles.DoomEmacs'
$state = @{ Apps = @('first', $doom, 'second'); Pinned = $false; Running = $true;
    Fingerprint = 'first icon'; Inspections = 0; Commands = 0; Moves = 0; FromShortcut = 0;
    BadMove = $false; IgnorePin = $false; Closed = 0 }
function Get-DotfilesTaskbarApp {
    foreach ($id in $state.Apps) { [pscustomobject]@{ Id = $id; Element = $null } }
}
function Get-DotfilesEmacsTaskbarFingerprint { if ($state.Pinned) { $state.Fingerprint } }
function Get-DotfilesTaskbarProcessId { 12345 }
function Get-DotfilesTaskbarPinCommand {
    param($Button)
    $state.Inspections++
    if (-not $Button) { $state.FromShortcut++ }
    [pscustomobject]@{ Pinned = $state.Pinned }
}
function Close-DotfilesTaskbarPinCommand {
    param($Command)
    if (-not $Command) { throw 'Expected a scoped pin command to close.' }
    $state.Closed++
}
function Invoke-DotfilesTaskbarPinCommand {
    param($Command)
    $state.Commands++
    if ($state.IgnorePin) { return }
    $state.Pinned = -not $Command.Pinned
    if ($state.Pinned -and $doom -notin $state.Apps) { $state.Apps += $doom }
    if (-not $state.Pinned -and -not $state.Running) { $state.Apps = @($state.Apps | Where-Object { $_ -cne $doom }) }
}
function Move-DotfilesTaskbarAppFirst {
    param($Button, $First)
    if ($Button.Id -cne $doom -or $First.Id -cne $state.Apps[0]) { throw 'The move did not target only Doom.' }
    $state.Moves++
    $others = @($state.Apps | Where-Object { $_ -cne $doom })
    if ($state.BadMove) { [array]::Reverse($others) }
    $state.Apps = @($doom) + $others
}
try {
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt -WhatIf
    if ($state.Inspections -or $state.Commands -or $state.Moves -or (Test-Path -LiteralPath $receipt)) {
        throw 'WhatIf sent input or saved state.'
    }
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt
    if (-not $state.Pinned -or ($state.Apps -join '|') -cne "$doom|first|second") {
        throw 'Doom was not pinned first while preserving other app order.'
    }
    $time = (Get-Item -LiteralPath $receipt).LastWriteTimeUtc
    $inspections = $state.Inspections
    $commands = $state.Commands
    $moves = $state.Moves
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt
    if ($state.Inspections -ne $inspections -or $state.Commands -ne $commands -or $state.Moves -ne $moves -or
        (Get-Item -LiteralPath $receipt).LastWriteTimeUtc -ne $time) {
        throw 'An unchanged first-position pin was not a true no-op.'
    }
    $state.Apps = @('first', $doom, 'second')
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt
    if ($state.Commands -ne $commands -or $state.Moves -ne $moves + 1 -or
        ($state.Apps -join '|') -cne "$doom|first|second") { throw 'An existing pin was not moved without re-pinning.' }
    $state.Fingerprint = 'new icon'
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt
    if ($state.Commands -ne $commands + 2 -or -not $state.Pinned) {
        throw 'Changed pin metadata did not re-pin only Doom to refresh its icon.'
    }
    $state.Pinned = $false
    $state.Running = $false
    $state.Apps = @('first', 'second')
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt
    if (-not $state.FromShortcut -or -not $state.Pinned -or ($state.Apps -join '|') -cne "$doom|first|second") {
        throw 'An absent app was not pinned from its registered shortcut.'
    }
    $state.Apps = @('first', $doom, 'second')
    $state.BadMove = $true
    $badReceipt = Join-Path $fixture 'bad.json'
    $failure = $null
    try { Set-DotfilesEmacsTaskbarFirst -ReceiptPath $badReceipt } catch { $failure = $_ }
    if (-not $failure -or $failure.Exception.Message -notmatch 'Other taskbar apps changed' -or
        (Test-Path -LiteralPath $badReceipt)) { throw 'A changed unrelated app order was accepted or recorded.' }
    $state.BadMove = $false
    $state.Pinned = $false
    $state.IgnorePin = $true
    $failure = $null
    try { Set-DotfilesEmacsTaskbarFirst -ReceiptPath $badReceipt } catch { $failure = $_ }
    if (-not $failure -or $failure.Exception.Message -notmatch 'did not retain' -or
        (Test-Path -LiteralPath $badReceipt)) { throw 'An unsuccessful Windows pin request was accepted or recorded.' }
    Add-Type -AssemblyName UIAutomationClient
    $element = [pscustomobject]@{}
    $element | Add-Member -MemberType ScriptMethod -Name GetCurrentPattern -Value {
        param($Pattern)
        throw "Rejected test pin pattern $Pattern"
    }
    $closed = $state.Closed
    $failure = $null
    try { & $nativePinCommand -Command ([pscustomobject]@{ Element = $element }) } catch { $failure = $_ }
    if (-not $failure -or $failure.Exception.Message -notmatch 'Rejected test pin pattern' -or
        $state.Closed -ne $closed + 1) { throw 'A rejected native pin action did not close its own shell menu.' }
    Write-Host 'PASS: pin first, preserve other order, no-input no-op, icon drift, absent app, WhatIf and explicit failures'
} finally {
    if (Test-Path -LiteralPath $fixture) { Remove-Item -LiteralPath $fixture -Recurse -Force }
}
