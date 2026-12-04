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

function Get-DotfilesShellPopup {
    $watch = [Diagnostics.Stopwatch]::StartNew()
    while ($watch.ElapsedMilliseconds -lt 5000) {
        $focus = [Windows.Automation.AutomationElement]::FocusedElement
        $owner = Get-Process -Id $focus.Current.ProcessId -ErrorAction Stop
        if ($owner.ProcessName -in @('explorer', 'ShellExperienceHost', 'ShellHost', 'SearchHost', 'StartMenuExperienceHost') -and
            $owner.SessionId -eq [Diagnostics.Process]::GetCurrentProcess().SessionId -and
            $owner.Path.StartsWith("$env:WINDIR\", [StringComparison]::OrdinalIgnoreCase) -and
            $focus.Current.ControlType -in @([Windows.Automation.ControlType]::MenuItem, [Windows.Automation.ControlType]::ListItem)) {
            $container = $focus
            $walker = [Windows.Automation.TreeWalker]::ControlViewWalker
            for ($i = 0; $i -lt 20; $i++) {
                $parent = $walker.GetParent($container)
                if (-not $parent -or $parent.Current.ProcessId -ne $owner.Id) { break }
                $container = $parent
            }
            return [pscustomobject]@{ Element = $container; ProcessId = $owner.Id }
        }
        Start-Sleep -Milliseconds 100
    }
    throw 'Windows did not expose the expected shell-owned pin menu.'
}

function Get-DotfilesTaskbarPinCommand {
    param($Button)
    $search = -not $Button
    if ($Button) {
        [Dotfiles.EmacsDesktop]::SendKeyChord([ushort[]]@(0x5B, 0x54))
        Start-Sleep -Milliseconds 150
        $Button.Element.SetFocus()
        if ([Windows.Automation.AutomationElement]::FocusedElement.Current.AutomationId -cne $Button.Id) {
            throw 'Doom taskbar focus changed; refusing to send context-menu input.'
        }
    } else {
        $shortcut = Join-Path ([Environment]::GetFolderPath('Programs')) 'Doom Emacs.lnk'
        if (-not (Test-Path -LiteralPath $shortcut -PathType Leaf) -or
            [Dotfiles.EmacsDesktop]::GetShortcutAppId($shortcut) -cne 'Dotfiles.DoomEmacs') {
            throw 'The approved Doom Start menu entry is required before taskbar pinning.'
        }
        [Dotfiles.EmacsDesktop]::SendKeyChord([ushort[]]@(0x5B, 0x53))
        $watch = [Diagnostics.Stopwatch]::StartNew()
        $ready = $false
        while ($watch.ElapsedMilliseconds -lt 5000) {
            $focus = [Windows.Automation.AutomationElement]::FocusedElement
            $owner = Get-Process -Id $focus.Current.ProcessId -ErrorAction Stop
            if ($owner.ProcessName -in @('SearchHost', 'ShellHost') -and
                $owner.SessionId -eq [Diagnostics.Process]::GetCurrentProcess().SessionId -and
                $owner.Path.StartsWith("$env:WINDIR\", [StringComparison]::OrdinalIgnoreCase) -and
                $focus.Current.ControlType -eq [Windows.Automation.ControlType]::Edit) {
                $ready = $true
                break
            }
            Start-Sleep -Milliseconds 100
        }
        if (-not $ready) { throw 'Windows Search did not expose its app-search field.' }
        Add-Type -AssemblyName System.Windows.Forms
        [Dotfiles.EmacsDesktop]::SendKeyChord([ushort[]]@(0x11, 0x41))
        [Windows.Forms.SendKeys]::SendWait('Doom Emacs')
        $app = $null
        $watch.Restart()
        while ($watch.ElapsedMilliseconds -lt 5000 -and -not $app) {
            $windows = [Windows.Automation.AutomationElement]::RootElement.FindAll(
                [Windows.Automation.TreeScope]::Children,
                [Windows.Automation.PropertyCondition]::new(
                    [Windows.Automation.AutomationElement]::ProcessIdProperty, $owner.Id))
            foreach ($window in $windows) {
                $items = $window.FindAll([Windows.Automation.TreeScope]::Descendants,
                    [Windows.Automation.PropertyCondition]::new(
                        [Windows.Automation.AutomationElement]::ControlTypeProperty, [Windows.Automation.ControlType]::ListItem))
                $app = @($items | Where-Object { $_.Current.Name.StartsWith('Doom Emacs,', [StringComparison]::Ordinal) } |
                    Sort-Object { $_.Current.BoundingRectangle.Top } | Select-Object -First 1)[0]
                if ($app) { break }
            }
            if (-not $app) { Start-Sleep -Milliseconds 100 }
        }
        if (-not $app) { throw 'Windows Search did not find the registered Doom app; no pin was changed.' }
        $app.SetFocus()
    }
    [Dotfiles.EmacsDesktop]::SendKeyChord([ushort[]]@(0x10, 0x79))
    $pinName = [Dotfiles.EmacsDesktop]::ShellString(5386)
    $unpinName = [Dotfiles.EmacsDesktop]::ShellString(5387)
    $watch = [Diagnostics.Stopwatch]::StartNew()
    while ($watch.ElapsedMilliseconds -lt 5000) {
        $popup = Get-DotfilesShellPopup
        $items = $popup.Element.FindAll([Windows.Automation.TreeScope]::Descendants, [Windows.Automation.Condition]::TrueCondition)
        foreach ($item in $items) {
            $id = $item.Current.AutomationId
            $name = $item.Current.Name.Replace('&', '')
            if ($id -in @('TaskbarPin', 'TaskbarUnpin') -or
                ($item.Current.ControlType -eq [Windows.Automation.ControlType]::MenuItem -and $name -in @($pinName, $unpinName))) {
                return [pscustomobject]@{
                    Element = $item; Pinned = ($id -eq 'TaskbarUnpin' -or $name -eq $unpinName)
                    ProcessId = $popup.ProcessId; Search = $search
                }
            }
        }
        Start-Sleep -Milliseconds 100
    }
    throw 'Windows did not expose a recognized pin/unpin action for Doom; no pin was changed.'
}

function Close-DotfilesTaskbarPinCommand {
    param($Command)
    for ($i = 0; $i -lt $(if ($Command.Search) { 2 } else { 1 }); $i++) {
        if ([Windows.Automation.AutomationElement]::FocusedElement.Current.ProcessId -ne $Command.ProcessId) { break }
        [Dotfiles.EmacsDesktop]::SendKeyChord([ushort[]]@(0x1B))
    }
}

function Invoke-DotfilesTaskbarPinCommand {
    param($Command)
    try { $Command.Element.GetCurrentPattern([Windows.Automation.InvokePattern]::Pattern).Invoke() }
    finally { Close-DotfilesTaskbarPinCommand -Command $Command }
    Start-Sleep -Milliseconds 250
}

function Move-DotfilesTaskbarAppFirst {
    param($Button, $First)
    $from = $Button.Element.Current.BoundingRectangle
    $to = $First.Element.Current.BoundingRectangle
    [Dotfiles.EmacsDesktop]::DragTaskbarButton([int]($from.X + $from.Width / 2), [int]($from.Y + $from.Height / 2),
        [int]($to.X + 4), [int]($to.Y + $to.Height / 2))
    Start-Sleep -Milliseconds 300
}

function Set-DotfilesEmacsTaskbarFirst {
    [CmdletBinding(SupportsShouldProcess)]
    param([string]$ReceiptPath)
    $id = 'Appid: Dotfiles.DoomEmacs'
    $before = @(Get-DotfilesTaskbarApp)
    $others = @($before | Where-Object Id -CNE $id | ForEach-Object { $_.Id })
    $fingerprint = Get-DotfilesEmacsTaskbarFingerprint
    $receipt = if (Test-Path -LiteralPath $ReceiptPath -PathType Leaf) {
        Get-Content -LiteralPath $ReceiptPath -Raw -ErrorAction Stop | ConvertFrom-Json
    }
    if ($before.Count -and $before[0].Id -ceq $id -and $fingerprint -and $receipt -and
        $receipt.fingerprint -ceq $fingerprint -and $receipt.processId -eq (Get-DotfilesTaskbarProcessId)) {
        Write-Host 'Already current: Doom pinned first (other pins untouched).' -ForegroundColor Gray
        return
    }
    if (-not $PSCmdlet.ShouldProcess('Doom Emacs taskbar button', 'Keep pinned first, preserving every other app order')) { return }
    $button = @($before | Where-Object Id -CEQ $id | Select-Object -First 1)[0]
    $command = Get-DotfilesTaskbarPinCommand -Button $button
    if ($command.Pinned -and $receipt -and $receipt.fingerprint -cne $fingerprint) {
        Invoke-DotfilesTaskbarPinCommand -Command $command
        $button = @(Get-DotfilesTaskbarApp | Where-Object Id -CEQ $id | Select-Object -First 1)[0]
        $command = Get-DotfilesTaskbarPinCommand -Button $button
    }
    if (-not $command.Pinned) {
        Invoke-DotfilesTaskbarPinCommand -Command $command
        $button = @(Get-DotfilesTaskbarApp | Where-Object Id -CEQ $id | Select-Object -First 1)[0]
        $command = Get-DotfilesTaskbarPinCommand -Button $button
        if (-not $command.Pinned) { Close-DotfilesTaskbarPinCommand -Command $command; throw 'Windows did not retain the Doom taskbar pin.' }
    }
    Close-DotfilesTaskbarPinCommand -Command $command
    $current = @(Get-DotfilesTaskbarApp)
    $button = @($current | Where-Object Id -CEQ $id | Select-Object -First 1)[0]
    if (-not $button) { throw 'The pinned Doom button is not visible; no position receipt saved.' }
    if ($current[0].Id -cne $id) { Move-DotfilesTaskbarAppFirst -Button $button -First $current[0] }
    $after = @(Get-DotfilesTaskbarApp)
    $actualOthers = @($after | Where-Object Id -CNE $id | ForEach-Object { $_.Id })
    if (-not $after.Count -or $after[0].Id -cne $id) { throw 'Doom was not placed first; no position receipt saved.' }
    if (($actualOthers -join '|') -cne ($others -join '|')) {
        throw 'Other taskbar apps changed during reconciliation; refusing to record an unverified order.'
    }
    $fingerprint = Get-DotfilesEmacsTaskbarFingerprint
    if (-not $fingerprint) { throw 'Windows did not persist the Doom shortcut; no position receipt saved.' }
    [void](Set-DotfilesInstallContent -Path $ReceiptPath -Content (
        @{ fingerprint = $fingerprint; processId = Get-DotfilesTaskbarProcessId } | ConvertTo-Json))
    Write-Host 'Doom Emacs pinned first; all other apps retain their order.' -ForegroundColor Green
}

if ($MyInvocation.InvocationName -ne '.') { Set-DotfilesEmacsTaskbarFirst -ReceiptPath $StatePath }
