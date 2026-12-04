#Requires -Version 7.3
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\install-emacs-taskbar.ps1"
Add-Type -AssemblyName UIAutomationClient
Add-Type -AssemblyName UIAutomationTypes
$nativePinCommand = ${function:Invoke-DotfilesTaskbarPinCommand}
$nativeGetCommand = ${function:Get-DotfilesTaskbarPinCommand}
$nativeCloseCommand = ${function:Close-DotfilesTaskbarPinCommand}
$nativeMove = ${function:Move-DotfilesTaskbarAppFirst}
$fixture = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot "..\.build\tests\pin-first-$([guid]::NewGuid().ToString('N'))"))
$receipt = Join-Path $fixture 'position.json'
$badReceipt = Join-Path $fixture 'bad.json'
$doom = 'Appid: Dotfiles.DoomEmacs'
$state = @{ Apps = @('first', $doom, 'second'); Pins = @('first', 'second');
    Inspections = 0; Commands = 0; Moves = 0; Closed = 0; BadMove = $false;
    LosePin = $false; IgnorePin = $false; Unavailable = $false; Unstable = $false; Reads = 0;
    Focus = $null; Elements = @{}; NativeInvocations = 0; DriftOnPattern = $false; Fingerprint = 'first icon'; SafeSave = $false }

function Get-TestElement {
    param([string]$Id, $Parent, $Label)
    $element = [pscustomobject]@{
        Current = [pscustomobject]@{
            ProcessId = 12345; AutomationId = $Id; Name = $Id; LabeledBy = $Label
            ControlType = [Windows.Automation.ControlType]::Menu; IsEnabled = $true; IsOffscreen = $false
        }
        Parent = $Parent
    }
    $element | Add-Member ScriptMethod SetFocus { $state.Focus = $state.WrongFocus }
    return $element
}
foreach ($id in @('first', $doom, 'second')) { $state.Elements[$id] = Get-TestElement $id }
function Get-DotfilesTaskbarApp {
    foreach ($id in $state.Apps) { [pscustomobject]@{ Id = $id; Element = $state.Elements[$id] } }
}
function Get-DotfilesPersistentTaskbarPin {
    $state.Reads++
    if ($state.Unavailable) { throw 'Persistent pin inspection unavailable in test.' }
    $pins = @($state.Pins)
    if ($state.Unstable -and $state.Reads % 2 -eq 0) { $pins = @('unexpected') }
    foreach ($id in $pins) {
        if ($state.SafeSave -and $id -ceq $doom) {
            [pscustomobject]@{ ParsingName = 'Doom Emacs (3).lnk~RF8a4de2.TMP'; AppId = $null }
            continue
        }
        [pscustomobject]@{ ParsingName = "$id.lnk"; AppId = $(if ($id -ceq $doom) { 'Dotfiles.DoomEmacs' } else { $id }) }
    }
}
function Get-DotfilesTaskbarProcessId { 12345 }
function Get-DotfilesEmacsTaskbarFingerprint { $state.Fingerprint }
function Get-DotfilesFocusedElement { $state.Focus }
function Get-DotfilesAutomationParent { param($Element) $Element.Parent }
function Test-DotfilesAutomationElementEqual { param($First, $Second) $First -and $Second -and [object]::ReferenceEquals($First, $Second) }
function Get-DotfilesTaskbarPinCommand {
    param($Button)
    if (-not $Button -or $Button.Id -cne $doom) { throw 'Pinning did not target a verified Doom button.' }
    $state.Inspections++
    [pscustomobject]@{ Pinned = $doom -cin $state.Pins }
}
function Close-DotfilesTaskbarPinCommand { param($Command) if ($Command) { $state.Closed++ } }
function Invoke-DotfilesTaskbarPinCommand {
    param($Command)
    if ($Command.Pinned) { throw 'Automatic unpinning must never be attempted.' }
    $state.Commands++
    if (-not $state.IgnorePin) { $state.Pins += $doom }
}
function Move-DotfilesTaskbarAppFirst {
    param($Button, $First)
    if ($Button.Id -cne $doom -or $First.Id -cne $state.Apps[0]) { throw 'The move did not target only Doom.' }
    $state.Moves++
    $others = @($state.Apps | Where-Object { $_ -cne $doom })
    if ($state.BadMove) { [array]::Reverse($others) }
    $state.Apps = @($doom) + $others
    $state.Pins = @($doom) + @($state.Pins | Where-Object { $_ -cne $doom -and (-not $state.LosePin -or $_ -cne 'second') })
}
function Assert-TestFailure {
    param([scriptblock]$Action, [string]$Message)
    $failure = $null
    try { & $Action } catch { $failure = $_ }
    if (-not $failure -or $failure.Exception.Message -notmatch $Message) {
        throw "Expected failure matching '$Message', got: $failure"
    }
}
try {
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt -WhatIf
    if ($state.Inspections -or $state.Commands -or $state.Moves -or (Test-Path -LiteralPath $receipt)) { throw 'WhatIf sent input or saved state.' }
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt
    if (($state.Pins -join '|') -cne "$doom|first|second" -or ($state.Apps -join '|') -cne "$doom|first|second") {
        throw 'Doom was not persistently pinned first while preserving other apps.'
    }
    $time = (Get-Item -LiteralPath $receipt).LastWriteTimeUtc
    $inspections = $state.Inspections; $commands = $state.Commands; $moves = $state.Moves
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt
    if ((Get-Item -LiteralPath $receipt).LastWriteTimeUtc -ne $time) { throw 'A healthy no-op rewrote its receipt.' }
    # A stale legacy receipt/fingerprint is metadata, not permission to unpin.
    [IO.File]::WriteAllText($receipt, '{"fingerprint":"old icon","processId":12345}')
    $state.Fingerprint = 'new icon'
    $time = (Get-Item -LiteralPath $receipt).LastWriteTimeUtc
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt
    if ($state.Inspections -ne $inspections -or $state.Commands -ne $commands -or $state.Moves -ne $moves -or
        (Get-Item -LiteralPath $receipt).LastWriteTimeUtc -ne $time) { throw 'Healthy/metadata-drift reconciliation sent input or rewrote state.' }
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $badReceipt
    if (Test-Path -LiteralPath $badReceipt) { throw 'A healthy first run created unnecessary state.' }

    $state.Apps = @('first', $doom, 'second'); $state.Pins = @('first', $doom, 'second')
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt
    if ($state.Commands -ne $commands -or $state.Moves -ne $moves + 1) { throw 'An existing pin was re-pinned instead of moved.' }
    $state.Apps = @('first', $doom, 'second'); $state.Pins = @('first', $doom, 'second'); $state.LosePin = $true
    Assert-TestFailure { Set-DotfilesEmacsTaskbarFirst -ReceiptPath $badReceipt } 'Persistent taskbar pin membership or order changed'
    if ('second' -cnotin $state.Apps -or 'second' -cin $state.Pins -or (Test-Path -LiteralPath $badReceipt)) {
        throw 'The lost persistent pin was not distinguished from its still-running button.'
    }
    $state.LosePin = $false; $state.Pins = @('first', $doom, 'second'); $state.Apps = @('first', $doom, 'second'); $state.BadMove = $true
    Assert-TestFailure { Set-DotfilesEmacsTaskbarFirst -ReceiptPath $badReceipt } 'Other taskbar apps changed'
    $state.BadMove = $false; $state.Pins = @('first', 'second'); $state.Apps = @('first', $doom, 'second'); $state.IgnorePin = $true
    Assert-TestFailure { Set-DotfilesEmacsTaskbarFirst -ReceiptPath $badReceipt } 'did not retain the persistent Doom pin'
    $state.IgnorePin = $false; $state.Apps = @('first', 'second')
    $commands = $state.Commands
    Assert-TestFailure { Set-DotfilesEmacsTaskbarFirst -ReceiptPath $badReceipt } 'No exact Doom taskbar button'
    if ($state.Commands -ne $commands) { throw 'An absent app caused unverified Search pinning.' }
    $state.Unavailable = $true
    Assert-TestFailure { Set-DotfilesEmacsTaskbarFirst -ReceiptPath $badReceipt } 'Persistent pin inspection unavailable'
    $state.Unavailable = $false; $state.Unstable = $true; $state.Reads = 0
    Assert-TestFailure { Get-DotfilesTaskbarPinSnapshot } 'changed during inspection'
    $state.Unstable = $false

    $state.Pins = @($doom, 'first', 'second'); $state.Apps = @($doom, 'first', 'second'); $state.SafeSave = $true
    $inspections = $state.Inspections; $commands = $state.Commands; $moves = $state.Moves
    Assert-TestFailure { Set-DotfilesEmacsTaskbarFirst -ReceiptPath $badReceipt } 'safe-save temporary shortcut'
    if ($state.Inspections -ne $inspections -or $state.Commands -ne $commands -or $state.Moves -ne $moves) {
        throw 'A corrupted safe-save pin caused menu input or another pin attempt.'
    }
    $state.SafeSave = $false
    Set-DotfilesEmacsTaskbarFirst -ReceiptPath $receipt
    if ($state.Inspections -ne $inspections -or $state.Commands -ne $commands -or $state.Moves -ne $moves) {
        throw 'A recovered first-position pin was not a no-input no-op.'
    }

    $state.Apps = @($doom, 'first', 'second')
    $button = @(Get-DotfilesTaskbarApp)[0]
    $alien = Get-TestElement 'other app'
    $wrongMenu = Get-TestElement 'menu' -Label $alien
    $state.Focus = Get-TestElement 'TaskbarPin' -Parent $wrongMenu
    Assert-TestFailure { Get-DotfilesShellPopup -Button $button } 'not associated with the intended Doom button'
    $state.WrongFocus = $alien
    Assert-TestFailure { & $nativeGetCommand -Button $button } 'focus changed'
    $wrongButton = [pscustomobject]@{ Id = $doom; Element = $alien }
    Assert-TestFailure { & $nativeGetCommand -Button $wrongButton } 'target changed or is ambiguous'
    Assert-TestFailure { & $nativeGetCommand } 'Search labels cannot verify'
    Assert-TestFailure { & $nativeMove -Button $button -First $button } 'focus changed'

    $popup = Get-TestElement 'menu' -Label $button.Element
    $item = Get-TestElement 'TaskbarPin' -Parent $popup
    $pattern = [pscustomobject]@{}
    $pattern | Add-Member ScriptMethod Invoke { $state.NativeInvocations++ }
    $item | Add-Member -MemberType ScriptMethod -Name GetCurrentPattern -Value ({
        param($PatternId)
        if (-not $PatternId) { throw 'Missing Invoke pattern.' }
        if ($state.DriftOnPattern) { $state.Focus = $alien }
        return $pattern
    }.GetNewClosure())
    $command = [pscustomobject]@{ Element = $item; Popup = $popup; Button = $button; Pinned = $false;
        AutomationId = 'TaskbarPin'; Name = 'TaskbarPin' }
    $state.Focus = $alien
    Assert-TestFailure { & $nativePinCommand -Command $command } 'menu focus changed'
    & $nativeCloseCommand -Command $command
    if ($state.NativeInvocations) { throw 'Focus drift invoked a stale menu item.' }
    $state.Focus = $item
    & $nativePinCommand -Command $command
    if ($state.NativeInvocations -ne 1) { throw 'A scoped pin command did not invoke exactly once.' }
    $state.DriftOnPattern = $true
    Assert-TestFailure { & $nativePinCommand -Command $command } 'menu focus changed'
    $state.DriftOnPattern = $false; $state.Focus = $item
    $item.Current.AutomationId = 'TaskbarUnpin'
    Assert-TestFailure { & $nativePinCommand -Command $command } 'pin command changed'
    $item.Current.AutomationId = 'TaskbarPin'
    $command.Pinned = $true
    Assert-TestFailure { & $nativePinCommand -Command $command } 'automatic unpinning is not supported'
    if ($state.NativeInvocations -ne 1 -or (Test-Path -LiteralPath $badReceipt)) { throw 'An unsafe mutation or receipt was accepted.' }
    Write-Host 'PASS: persistent membership/order, lost running-app pin, no-op/metadata drift, WhatIf, unsupported inspection and target/menu/focus guards'
} finally {
    if (Test-Path -LiteralPath $fixture) { Remove-Item -LiteralPath $fixture -Recurse -Force }
}
