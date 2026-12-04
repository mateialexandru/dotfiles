#Requires -Version 7.3
param([string]$StatePath = (Join-Path $env:LOCALAPPDATA 'dotfiles\install-state\doom-taskbar-position.json'))

$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\emacs-desktop.ps1"
. "$PSScriptRoot\install-state.ps1"

function Get-DotfilesTaskbarApp {
    Add-Type -AssemblyName UIAutomationClient
    Add-Type -AssemblyName UIAutomationTypes
    $bar = [Windows.Automation.AutomationElement]::RootElement.FindFirst(
        [Windows.Automation.TreeScope]::Children,
        [Windows.Automation.PropertyCondition]::new(
            [Windows.Automation.AutomationElement]::ClassNameProperty, 'Shell_TrayWnd'))
    if (-not $bar) { throw 'An unlocked interactive Windows taskbar is required to reconcile the Doom pin.' }
    $buttons = $bar.FindAll([Windows.Automation.TreeScope]::Descendants,
        [Windows.Automation.PropertyCondition]::new(
            [Windows.Automation.AutomationElement]::ClassNameProperty, 'Taskbar.TaskListButtonAutomationPeer'))
    foreach ($button in @($buttons | Sort-Object { $_.Current.BoundingRectangle.X })) {
        [pscustomobject]@{ Id = $button.Current.AutomationId; Element = $button }
    }
}

function Get-DotfilesFocusedElement {
    [Windows.Automation.AutomationElement]::FocusedElement
}

function Get-DotfilesAutomationParent {
    param($Element)
    [Windows.Automation.TreeWalker]::ControlViewWalker.GetParent($Element)
}

function Test-DotfilesAutomationElementEqual {
    param($First, $Second)
    $First -and $Second -and [Windows.Automation.Automation]::Compare($First, $Second)
}

function Test-DotfilesElementWithin {
    param($Element, $Container)
    for ($i = 0; $Element -and $i -lt 32; $i++) {
        if (Test-DotfilesAutomationElementEqual $Element $Container) { return $true }
        $Element = Get-DotfilesAutomationParent $Element
    }
    return $false
}

function Assert-DotfilesDoomTaskbarButton {
    param($Button, [switch]$Focused)
    $current = @(Get-DotfilesTaskbarApp | Where-Object Id -CEQ 'Appid: Dotfiles.DoomEmacs')
    if (-not $Button -or $Button.Id -cne 'Appid: Dotfiles.DoomEmacs' -or $current.Count -ne 1 -or
        $Button.Element.Current.ProcessId -ne (Get-DotfilesTaskbarProcessId) -or
        -not (Test-DotfilesAutomationElementEqual $Button.Element $current[0].Element)) {
        throw 'Doom taskbar target changed or is ambiguous; refusing input.'
    }
    if ($Focused -and -not (Test-DotfilesAutomationElementEqual (Get-DotfilesFocusedElement) $Button.Element)) {
        throw 'Doom taskbar focus changed; refusing input.'
    }
}

function Assert-DotfilesTaskbarPopup {
    param($Popup, $Button)
    Assert-DotfilesDoomTaskbarButton $Button
    # A shell process, a label, and temporal proximity do not identify a menu's app.
    if ($Popup.Current.ProcessId -ne $Button.Element.Current.ProcessId -or
        (-not (Test-DotfilesElementWithin $Popup $Button.Element) -and
         -not (Test-DotfilesAutomationElementEqual $Popup.Current.LabeledBy $Button.Element))) {
        throw 'The shell menu is not associated with the intended Doom button; refusing input.'
    }
    if (-not (Test-DotfilesElementWithin (Get-DotfilesFocusedElement) $Popup)) {
        throw 'Doom menu focus changed; refusing input.'
    }
}

function Get-DotfilesShellPopup {
    param($Button)
    $watch = [Diagnostics.Stopwatch]::StartNew()
    while ($watch.ElapsedMilliseconds -lt 5000) {
        Assert-DotfilesDoomTaskbarButton $Button
        $focus = Get-DotfilesFocusedElement
        if (-not (Test-DotfilesAutomationElementEqual $focus $Button.Element)) {
            $container = $focus
            for ($i = 0; $container -and $i -lt 20; $i++) {
                if ($container.Current.ProcessId -ne $Button.Element.Current.ProcessId) { break }
                if ($container.Current.ControlType -eq [Windows.Automation.ControlType]::Menu) {
                    Assert-DotfilesTaskbarPopup -Popup $container -Button $Button
                    return $container
                }
                $container = Get-DotfilesAutomationParent $container
            }
            throw 'Focus left the Doom button without an associated menu; refusing input.'
        }
        Start-Sleep -Milliseconds 100
    }
    throw 'Windows did not expose a menu associated with the Doom button.'
}

function Get-DotfilesTaskbarPinCommand {
    param($Button)
    if (-not $Button) {
        throw 'No exact Doom taskbar button is available. Search labels cannot verify the registered local app; refusing automatic pinning.'
    }
    Assert-DotfilesDoomTaskbarButton $Button
    $Button.Element.SetFocus()
    Assert-DotfilesDoomTaskbarButton $Button -Focused
    [Dotfiles.EmacsDesktop]::SendKeyChord([ushort[]]@(0x10, 0x79))
    $popup = Get-DotfilesShellPopup -Button $Button
    $pinName = [Dotfiles.EmacsDesktop]::ShellString(5386)
    $unpinName = [Dotfiles.EmacsDesktop]::ShellString(5387)
    $items = $popup.FindAll([Windows.Automation.TreeScope]::Descendants,
        [Windows.Automation.PropertyCondition]::new(
            [Windows.Automation.AutomationElement]::ControlTypeProperty, [Windows.Automation.ControlType]::MenuItem))
    $commands = @($items | Where-Object {
        $_.Current.AutomationId -in @('TaskbarPin', 'TaskbarUnpin') -or
        $_.Current.Name.Replace('&', '') -in @($pinName, $unpinName)
    })
    if ($commands.Count -ne 1) { throw 'The associated Doom menu has no unique pin command; no pin was changed.' }
    $item = $commands[0]
    [pscustomobject]@{
        Element = $item; Popup = $popup; Button = $Button
        AutomationId = $item.Current.AutomationId; Name = $item.Current.Name
        Pinned = ($item.Current.AutomationId -eq 'TaskbarUnpin' -or $item.Current.Name.Replace('&', '') -eq $unpinName)
    }
}

function Close-DotfilesTaskbarPinCommand {
    param($Command)
    # Never dismiss another application's menu after focus drift (including on failure).
    try { Assert-DotfilesTaskbarPopup -Popup $Command.Popup -Button $Command.Button }
    catch { return }
    [Dotfiles.EmacsDesktop]::SendKeyChord([ushort[]]@(0x1B))
}

function Invoke-DotfilesTaskbarPinCommand {
    param($Command)
    try {
        Assert-DotfilesTaskbarPopup -Popup $Command.Popup -Button $Command.Button
        if ($Command.Pinned -or -not (Test-DotfilesElementWithin $Command.Element $Command.Popup) -or
            -not $Command.Element.Current.IsEnabled -or $Command.Element.Current.IsOffscreen -or
            $Command.Element.Current.AutomationId -cne $Command.AutomationId -or
            $Command.Element.Current.Name -cne $Command.Name -or
            $Command.Element.Current.AutomationId -ceq 'TaskbarUnpin' -or
            $Command.Element.Current.Name.Replace('&', '') -ceq [Dotfiles.EmacsDesktop]::ShellString(5387) -or
            ($Command.Element.Current.AutomationId -cne 'TaskbarPin' -and
             $Command.Element.Current.Name.Replace('&', '') -cne [Dotfiles.EmacsDesktop]::ShellString(5386))) {
            throw 'Doom pin command changed; refusing invocation (automatic unpinning is not supported).'
        }
        $pattern = $Command.Element.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern)
        Assert-DotfilesTaskbarPopup -Popup $Command.Popup -Button $Command.Button
        $pattern.Invoke()
    } finally { Close-DotfilesTaskbarPinCommand -Command $Command }
    Start-Sleep -Milliseconds 250
}

function Move-DotfilesTaskbarAppFirst {
    param($Button, $First)
    Assert-DotfilesDoomTaskbarButton $Button
    $current = @(Get-DotfilesTaskbarApp)
    if (-not $current.Count -or -not (Test-DotfilesAutomationElementEqual $First.Element $current[0].Element)) {
        throw 'The first taskbar target changed; refusing drag input.'
    }
    $Button.Element.SetFocus()
    Assert-DotfilesDoomTaskbarButton $Button -Focused
    $from = $Button.Element.Current.BoundingRectangle
    $to = $First.Element.Current.BoundingRectangle
    if ($from.IsEmpty -or $to.IsEmpty -or $from.Width -le 0 -or $to.Width -le 0) {
        throw 'Taskbar target bounds are unavailable; refusing drag input.'
    }
    Assert-DotfilesDoomTaskbarButton $Button -Focused
    [Dotfiles.EmacsDesktop]::DragTaskbarButton([int]($from.X + $from.Width / 2), [int]($from.Y + $from.Height / 2),
        [int]($to.X + 4), [int]($to.Y + $to.Height / 2))
    Start-Sleep -Milliseconds 300
}

function Set-DotfilesEmacsTaskbarFirst {
    [CmdletBinding(SupportsShouldProcess)]
    param([string]$ReceiptPath)
    $id = 'Appid: Dotfiles.DoomEmacs'
    $pinsBefore = Get-DotfilesTaskbarPinSnapshot
    Assert-DotfilesTaskbarPinLink $pinsBefore
    $before = @(Get-DotfilesTaskbarApp)
    $buttons = @($before | Where-Object Id -CEQ $id)
    $doomPins = @($pinsBefore.Pins | Where-Object AppId -CEQ 'Dotfiles.DoomEmacs')
    if ($buttons.Count -gt 1 -or $doomPins.Count -gt 1) { throw 'Doom taskbar identity is ambiguous; refusing changes.' }
    if ($doomPins.Count -eq 1 -and $pinsBefore.Pins[0].AppId -ceq 'Dotfiles.DoomEmacs' -and
        $before.Count -and $before[0].Id -ceq $id) {
        Write-Host 'Already current: Doom persistently pinned first (no input or state changes).' -ForegroundColor Gray
        return
    }
    if (-not $PSCmdlet.ShouldProcess('Doom Emacs taskbar button', 'Keep pinned first, preserving persistent unrelated pins and order')) { return }
    if (-not $buttons.Count) { throw 'No exact Doom taskbar button is available; refusing unverified Search pinning or shell input.' }
    $others = @($before | Where-Object Id -CNE $id | ForEach-Object { $_.Id })
    Assert-DotfilesTaskbarPinsPreserved -Before $pinsBefore -After (Get-DotfilesTaskbarPinSnapshot)
    if (-not $doomPins.Count) {
        $command = Get-DotfilesTaskbarPinCommand -Button $buttons[0]
        if ($command.Pinned) {
            Close-DotfilesTaskbarPinCommand $command
            throw 'The Doom menu disagrees with persistent pin membership; refusing changes.'
        }
        Assert-DotfilesTaskbarPinsPreserved -Before $pinsBefore -After (Get-DotfilesTaskbarPinSnapshot)
        Invoke-DotfilesTaskbarPinCommand -Command $command
    }
    $pinsCurrent = Get-DotfilesTaskbarPinSnapshot
    Assert-DotfilesTaskbarPinsPreserved -Before $pinsBefore -After $pinsCurrent -AllowDoomChange
    if (@($pinsCurrent.Pins | Where-Object AppId -CEQ 'Dotfiles.DoomEmacs').Count -ne 1) {
        throw 'Windows did not retain the persistent Doom pin; no position receipt saved.'
    }
    $current = @(Get-DotfilesTaskbarApp)
    $button = @($current | Where-Object Id -CEQ $id)
    if ($button.Count -ne 1) { throw 'The persistent Doom pin has no unique visible button; no position receipt saved.' }
    if ($current[0].Id -cne $id -or $pinsCurrent.Pins[0].AppId -cne 'Dotfiles.DoomEmacs') {
        Assert-DotfilesTaskbarPinsPreserved -Before $pinsCurrent -After (Get-DotfilesTaskbarPinSnapshot)
        Move-DotfilesTaskbarAppFirst -Button $button[0] -First $current[0]
    }
    $pinsAfter = Get-DotfilesTaskbarPinSnapshot
    Assert-DotfilesTaskbarPinsPreserved -Before $pinsBefore -After $pinsAfter -AllowDoomChange
    $after = @(Get-DotfilesTaskbarApp)
    if (-not $pinsAfter.Pins.Count -or $pinsAfter.Pins[0].AppId -cne 'Dotfiles.DoomEmacs' -or
        @($pinsAfter.Pins | Where-Object AppId -CEQ 'Dotfiles.DoomEmacs').Count -ne 1 -or
        -not $after.Count -or $after[0].Id -cne $id) {
        throw 'Doom was not persistently pinned first; no position receipt saved.'
    }
    $actualOthers = @($after | Where-Object Id -CNE $id | ForEach-Object { $_.Id })
    if ((ConvertTo-Json -InputObject $actualOthers -Compress) -cne (ConvertTo-Json -InputObject $others -Compress)) {
        throw 'Other taskbar apps changed during reconciliation; no position receipt saved.'
    }
    [void](Set-DotfilesInstallContent -Path $ReceiptPath -Content (
        @{ processId = $pinsAfter.ProcessId; pins = Get-DotfilesTaskbarPinSignature $pinsAfter.Pins } | ConvertTo-Json))
    Write-Host 'Doom Emacs persistently pinned first; all other pins retain membership and order.' -ForegroundColor Green
}

if ($MyInvocation.InvocationName -ne '.') { Set-DotfilesEmacsTaskbarFirst -ReceiptPath $StatePath }
