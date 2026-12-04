#Requires -Version 7.3
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\emacs-desktop.ps1"
foreach ($name in @('', 'Doom Emacs (2) - 1 running window pinned')) {
    $state = Get-DotfilesEmacsTaskbarButtonState -Name $name -AutomationId 'Appid: Dotfiles.DoomEmacs' -ShellProcessId 123
    if (-not $state -or $state.Stale) { throw 'A renamed or unnamed managed taskbar button was missed.' }
}
$legacy = Get-DotfilesEmacsTaskbarButtonState -Name 'Doom Emacs (2) - 1 running window pinned' -AutomationId 'Appid: old' -ShellProcessId 123
if (-not $legacy.Stale) { throw 'A renamed legacy Doom pin was not identified as stale.' }
if (Get-DotfilesEmacsTaskbarButtonState -Name 'Emacs - 1 running window' -AutomationId 'Appid: GNU.Emacs' -ShellProcessId 123) {
    throw 'An explicit standalone Emacs window was treated as a managed Doom pin.'
}
Write-Host 'PASS: renamed and unnamed Doom taskbar buttons are recognized without including standalone Emacs'
$work = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot "..\.build\tests\desktop-$([guid]::NewGuid().ToString('N'))"))
New-Item -ItemType Directory -Path $work | Out-Null
try {
    $path = Join-Path $work 'Doom Emacs.lnk'
    $shell = New-Object -ComObject WScript.Shell
    $shortcut = $shell.CreateShortcut($path)
    $shortcut.TargetPath = $env:ComSpec
    $shortcut.Save()
    [Dotfiles.EmacsDesktop]::SetShortcutAppId($path, 'Dotfiles.DoomEmacs.Test')
    if ([Dotfiles.EmacsDesktop]::GetShortcutAppId($path) -cne 'Dotfiles.DoomEmacs.Test') {
        throw 'Shortcut application identity did not persist.'
    }
    $before = [IO.File]::GetLastWriteTimeUtc($path)
    [Dotfiles.EmacsDesktop]::SetShortcutAppId($path, 'Dotfiles.DoomEmacs.Test')
    if ([IO.File]::GetLastWriteTimeUtc($path) -ne $before) {
        throw 'Unchanged shortcut identity must not rewrite the shortcut.'
    }
    Write-Host 'PASS: shortcut identity persists and unchanged reconciliation is a no-op'

    $command = '"' + $env:ComSpec + '"'
    $icon = "$env:SystemRoot\System32\shell32.dll,-1"
    if (-not [Dotfiles.EmacsDesktop]::SetShortcutIdentity($path, 'Dotfiles.DoomEmacs.Test', $command, $icon)) {
        throw 'An AppID-only shortcut must also receive shell icon and relaunch metadata.'
    }
    $before = [IO.File]::GetLastWriteTimeUtc($path)
    if ([Dotfiles.EmacsDesktop]::SetShortcutIdentity($path, 'Dotfiles.DoomEmacs.Test', $command, $icon) -or
        [IO.File]::GetLastWriteTimeUtc($path) -ne $before) {
        throw 'Unchanged shell metadata must not rewrite a shortcut.'
    }
    Write-Host 'PASS: shell icon and relaunch metadata are reconciled independently of an already-correct AppID'

    Add-Type @'
using System;
using System.ComponentModel;
using System.Runtime.InteropServices;
public static class EmacsTestWindow {
    private delegate IntPtr Procedure(IntPtr window, uint message, IntPtr first, IntPtr second);
    private static readonly Procedure Callback = DefWindowProc;
    [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)]
    private struct WindowClass {
        public uint Style; public IntPtr Procedure; public int ClassExtra, WindowExtra;
        public IntPtr Instance, Icon, Cursor, Background;
        public string Menu, Name;
    }
    [DllImport("user32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
    private static extern ushort RegisterClass(ref WindowClass cls);
    [DllImport("kernel32.dll", CharSet = CharSet.Unicode)] private static extern IntPtr GetModuleHandle(string name);
    [DllImport("user32.dll", CharSet = CharSet.Unicode)]
    private static extern IntPtr DefWindowProc(IntPtr window, uint message, IntPtr first, IntPtr second);
    [DllImport("user32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
    private static extern IntPtr CreateWindowEx(uint extended, string cls, string name, uint style,
        int x, int y, int width, int height, IntPtr parent, IntPtr menu, IntPtr instance, IntPtr data);
    [DllImport("user32.dll")] public static extern bool DestroyWindow(IntPtr window);
    public static IntPtr Create() {
        var cls = new WindowClass { Name = "Emacs", Instance = GetModuleHandle(null),
            Procedure = Marshal.GetFunctionPointerForDelegate(Callback) };
        if (RegisterClass(ref cls) == 0) throw new Win32Exception();
        var window = CreateWindowEx(0, cls.Name, "Hidden desktop regression", 0, 0, 0, 100, 100,
            IntPtr.Zero, IntPtr.Zero, cls.Instance, IntPtr.Zero);
        if (window == IntPtr.Zero) throw new Win32Exception();
        return window;
    }
}
'@
    $window = [EmacsTestWindow]::Create()
    try {
        if (-not [Dotfiles.EmacsDesktop]::SetWindowIdentity($window, $PID, 'Dotfiles.DoomEmacs.Test', $command, $icon)) {
            throw 'An existing Emacs window did not receive its shell metadata.'
        }
        $identity = [Dotfiles.EmacsDesktop]::GetWindowIdentity($window)
        if (($identity -join '|') -cne (@('Dotfiles.DoomEmacs.Test', $command, $icon, 'Doom Emacs') -join '|')) {
            throw 'Window shell metadata did not persist correctly.'
        }
        if ([Dotfiles.EmacsDesktop]::SetWindowIdentity($window, $PID, 'Dotfiles.DoomEmacs.Test', $command, $icon)) {
            throw 'Unchanged window reconciliation must be a no-op.'
        }
        if ($window -notin [Dotfiles.EmacsDesktop]::GetEmacsWindows($PID)) {
            throw 'Installation cannot discover an existing Emacs window.'
        }
    } finally { [void][EmacsTestWindow]::DestroyWindow($window) }
    Write-Host 'PASS: existing frames receive complete shell metadata and repeated application is a no-op'

    Add-Type -AssemblyName System.Windows.Forms
    $form = [Windows.Forms.Form]::new()
    try {
        $failed = $false
        try { [Dotfiles.EmacsDesktop]::SetWindowIdentity($form.Handle, $PID, 'Dotfiles.DoomEmacs.Test', 'cmd.exe', 'test.ico,0') }
        catch {
            if ($_.ToString() -notmatch 'does not belong to the requested Emacs process') { throw }
            $failed = $true
        }
        if (-not $failed -or [Dotfiles.EmacsDesktop]::GetWindowAppId($form.Handle)) {
            throw 'Desktop integration must leave unrelated windows unchanged.'
        }
    } finally { $form.Dispose() }
    Write-Host 'PASS: unrelated windows are rejected without changing their application identity'
} finally { Remove-Item -LiteralPath $work -Recurse -Force }

& {
    $shellTest = @{ Stale = $false; Stops = 0; Owner = $true; ProcessId = 876543; Fingerprint = 'first'; Invisible = $false;
        Pins = @('Dotfiles.DoomEmacs', 'first', 'second'); RunningButtons = @('Dotfiles.DoomEmacs', 'first', 'second');
        LosePin = $false; DriftBeforeStop = $false; SafeSave = $false }
    $cacheDirectory = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot "..\.build\tests\taskbar-cache-$([guid]::NewGuid().ToString('N'))"))
    $statePath = Join-Path $cacheDirectory 'receipt.json'
    function Get-DotfilesEmacsTaskbarState {
        if (-not $shellTest.Invisible) {
            [pscustomobject]@{ ShellProcessId = $shellTest.ProcessId; Stale = $shellTest.Stale }
        }
    }
    function Get-DotfilesTaskbarProcessId { $shellTest.ProcessId }
    function Get-DotfilesEmacsTaskbarFingerprint { $shellTest.Fingerprint }
    function Get-DotfilesPersistentTaskbarPin {
        foreach ($id in $shellTest.Pins) {
            if ($shellTest.SafeSave -and $id -ceq 'Dotfiles.DoomEmacs') {
                [pscustomobject]@{ ParsingName = 'Doom Emacs (3).lnk~RF8a4de2.TMP'; AppId = $null }
            } else { [pscustomobject]@{ ParsingName = "$id.lnk"; AppId = $id } }
        }
    }
    function Get-CimInstance {
        param($ClassName, $Filter, $Property, $ErrorAction)
        if ($ClassName -ne 'Win32_Process' -or $Filter -ne "ProcessId = $($shellTest.ProcessId)" -or
            ($Property -join ',') -ne 'ProcessId,ExecutablePath,SessionId' -or $ErrorAction -ne 'Stop') {
            throw 'Unexpected Explorer process query.'
        }
        [pscustomobject]@{
            ExecutablePath = Join-Path $env:WINDIR 'explorer.exe'
            SessionId = [Diagnostics.Process]::GetCurrentProcess().SessionId
        }
    }
    function Invoke-CimMethod {
        param($InputObject, $MethodName, $ErrorAction)
        if ($InputObject.ExecutablePath -ne (Join-Path $env:WINDIR 'explorer.exe') -or
            $MethodName -ne 'GetOwnerSid' -or $ErrorAction -ne 'Stop') { throw 'Unexpected ownership query.' }
        if ($shellTest.DriftBeforeStop) { $shellTest.Pins = @('Dotfiles.DoomEmacs', 'first') }
        [pscustomobject]@{ ReturnValue = 0; Sid = $(if ($shellTest.Owner) {
            [Security.Principal.WindowsIdentity]::GetCurrent().User.Value
        } else { 'S-1-0-0' }) }
    }
    function Stop-Process {
        param($Id, [switch]$Force, $ErrorAction)
        if ($Id -ne $shellTest.ProcessId -or -not $Force -or $ErrorAction -ne 'Stop') { throw 'Unexpected process termination.' }
        $shellTest.Stops++
        $shellTest.ProcessId++
        $shellTest.Stale = $false
        if ($shellTest.LosePin) { $shellTest.Pins = @('Dotfiles.DoomEmacs', 'first') }
    }
    function Start-Process { throw 'An already-restored Explorer shell must not be started again.' }
    try {
        Repair-DotfilesEmacsTaskbar -StatePath $statePath -WhatIf
        if ($shellTest.Stops -or (Test-Path -LiteralPath $statePath)) { throw 'WhatIf changed Explorer or saved a cache receipt.' }
        Repair-DotfilesEmacsTaskbar -StatePath $statePath
        $receiptTime = (Get-Item -LiteralPath $statePath).LastWriteTimeUtc
        Repair-DotfilesEmacsTaskbar -StatePath $statePath
        if ($shellTest.Stops -ne 1 -or (Get-Item -LiteralPath $statePath).LastWriteTimeUtc -ne $receiptTime) {
            throw 'An explicit icon refresh must run even with a correct AppID, then become a no-op.'
        }
        $shellTest.Fingerprint = 'changed icon'
        Repair-DotfilesEmacsTaskbar -StatePath $statePath
        $shellTest.Stale = $true
        Repair-DotfilesEmacsTaskbar -StatePath $statePath
        if ($shellTest.Stops -ne 3) { throw 'Changed pin metadata and stale identities must invalidate the cache receipt.' }
        $shellTest.LosePin = $true
        $failure = $null
        $lostReceipt = Join-Path $cacheDirectory 'lost-pin.json'
        try { Repair-DotfilesEmacsTaskbar -StatePath $lostReceipt } catch { $failure = $_ }
        if (-not $failure -or $failure.Exception.Message -notmatch 'Persistent taskbar pin membership or order changed' -or
            $shellTest.Stops -ne 4 -or 'second' -notin $shellTest.RunningButtons -or
            (Test-Path -LiteralPath $lostReceipt)) { throw 'Explorer refresh accepted a lost pin whose running button remains.' }
        $shellTest.LosePin = $false
        $shellTest.Pins = @('Dotfiles.DoomEmacs', 'first', 'second')
        $shellTest.DriftBeforeStop = $true
        $failure = $null
        try { Repair-DotfilesEmacsTaskbar -StatePath $lostReceipt } catch { $failure = $_ }
        if (-not $failure -or $failure.Exception.Message -notmatch 'Persistent taskbar pin membership or order changed' -or
            $shellTest.Stops -ne 4) { throw 'A changed baseline was not rejected before Explorer restart.' }
        $shellTest.DriftBeforeStop = $false
        $shellTest.Pins = @('Dotfiles.DoomEmacs', 'first', 'second')
        $shellTest.Stale = $true
        $shellTest.Owner = $false
        $failed = $false
        try { Repair-DotfilesEmacsTaskbar -StatePath $statePath } catch {
            if ($_.ToString() -notmatch 'outside the current user') { throw }
            $failed = $true
        }
        if (-not $failed -or $shellTest.Stops -ne 4) { throw 'An Explorer process owned by someone else must be left alone.' }
        $shellTest.Invisible = $true
        $failed = $false
        try { Repair-DotfilesEmacsTaskbar -StatePath $statePath } catch {
            if ($_.ToString() -notmatch 'cache health is unknown') { throw }
            $failed = $true
        }
        if (-not $failed -or $shellTest.Stops -ne 4) { throw 'An uninspectable pinned taskbar was silently reported as healthy.' }
        $shellTest.SafeSave = $true
        $failure = $null
        try { Repair-DotfilesEmacsTaskbar -StatePath $statePath } catch { $failure = $_ }
        if (-not $failure -or $failure.Exception.Message -notmatch 'safe-save temporary shortcut' -or $shellTest.Stops -ne 4) {
            throw 'A safe-save-corrupted Doom pin was reported as unpinned/healthy or restarted Explorer.'
        }
        $shellTest.SafeSave = $false
        $shellTest.Fingerprint = $null
        $shellTest.Pins = @('first', 'second')
        Repair-DotfilesEmacsTaskbar -StatePath $statePath
        if ($shellTest.Stops -ne 4) { throw 'An unpinned application must not restart Explorer.' }
        Write-Host 'PASS: explicit refresh preserves persistent pins/order, detects lost running-app pins and baseline drift, stable receipts, WhatIf and shell ownership'
    } finally {
        if (Test-Path -LiteralPath $cacheDirectory) { Remove-Item -LiteralPath $cacheDirectory -Recurse -Force }
    }
}

& {
    $fixture = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot "..\.build\tests\pin-rename-$([guid]::NewGuid().ToString('N'))"))
    $previousAppData = $env:APPDATA
    $env:APPDATA = $fixture
    $directory = Join-Path $fixture 'Microsoft\Internet Explorer\Quick Launch\User Pinned\TaskBar'
    [void][IO.Directory]::CreateDirectory($directory)
    $original = Join-Path $directory 'Doom Emacs (3).lnk'
    $temporary = "$original~RF8a4de2.TMP"
    $target = Join-Path $fixture 'doom-launcher.exe'
    [IO.File]::WriteAllText($original, 'mock shortcut; no shell writes')
    [IO.File]::WriteAllText($target, 'mock launcher; never executed')
    $doomPin = [pscustomobject]@{ ParsingName = $original; AppId = 'Dotfiles.DoomEmacs' }
    $first = [pscustomobject]@{ ParsingName = 'first.lnk'; AppId = 'first' }
    $second = [pscustomobject]@{ ParsingName = 'second.lnk'; AppId = 'second' }
    $baseline = [pscustomobject]@{ ProcessId = 12345; Pins = @($first, $doomPin, $second) }
    $corrupt = [pscustomobject]@{ ProcessId = 12345; Pins = @($first,
        [pscustomobject]@{ ParsingName = $temporary; AppId = $null }, $second) }
    $renameTest = @{ Snapshot = $corrupt; Calls = 0; AppId = 'Dotfiles.DoomEmacs'; Target = $target; LoseOther = $false }
    function Get-DotfilesTaskbarPinSnapshot { $renameTest.Snapshot }
    function Get-DotfilesEmacsTaskbarLinkIdentity {
        param($Path)
        if ($Path -cne $original) { throw 'Only the known baseline Doom shortcut may be read.' }
        [pscustomobject]@{ AppId = $renameTest.AppId; TargetPath = $renameTest.Target }
    }
    function Invoke-DotfilesEmacsTaskbarRenameNotification {
        param($TemporaryPath, $OriginalPath, $ShellProcessId)
        if ($TemporaryPath -cne $temporary -or $OriginalPath -cne $original -or $ShellProcessId -ne 12345) {
            throw 'Rename notification did not target the exact known Doom artifact.'
        }
        $renameTest.Calls++
        $renameTest.Snapshot = if ($renameTest.LoseOther) {
            [pscustomobject]@{ ProcessId = 12345; Pins = @($first, $doomPin) }
        } else { $baseline }
    }
    function Assert-RenameFailure {
        param([scriptblock]$Action, [string]$Message)
        $failure = $null
        try { & $Action } catch { $failure = $_ }
        if (-not $failure -or $failure.Exception.Message -notmatch $Message) { throw "Expected '$Message', got: $failure" }
    }
    try {
        Repair-DotfilesEmacsTaskbarLinkRename -Baseline $baseline -ExpectedTargetPath $target -WhatIf
        if ($renameTest.Calls) { throw 'Rename recovery WhatIf sent a shell notification.' }
        Repair-DotfilesEmacsTaskbarLinkRename -Baseline $baseline -ExpectedTargetPath $target
        Repair-DotfilesEmacsTaskbarLinkRename -Baseline $baseline -ExpectedTargetPath $target
        if ($renameTest.Calls -ne 1) { throw 'Recovered Doom pin was not a true no-op.' }
        $renameTest.Snapshot = $corrupt; $renameTest.AppId = 'Other.App'
        Assert-RenameFailure { Repair-DotfilesEmacsTaskbarLinkRename -Baseline $baseline -ExpectedTargetPath $target } 'does not target the approved native launcher'
        $renameTest.AppId = 'Dotfiles.DoomEmacs'; $renameTest.Target = 'unapproved.exe'
        Assert-RenameFailure { Repair-DotfilesEmacsTaskbarLinkRename -Baseline $baseline -ExpectedTargetPath $target } 'does not target the approved native launcher'
        $renameTest.Target = $target
        [IO.File]::WriteAllText($temporary, 'must not be treated as a missing rename')
        Assert-RenameFailure { Repair-DotfilesEmacsTaskbarLinkRename -Baseline $baseline -ExpectedTargetPath $target } 'not the exact missing safe-save rename'
        Remove-Item -LiteralPath $temporary -Force
        $renameTest.Snapshot = [pscustomobject]@{ ProcessId = 12345; Pins = @($second, $corrupt.Pins[1], $first) }
        Assert-RenameFailure { Repair-DotfilesEmacsTaskbarLinkRename -Baseline $baseline -ExpectedTargetPath $target } 'Unrelated persistent pins or order differ'
        if ($renameTest.Calls -ne 1) { throw 'An unverified recovery sent a shell notification.' }
        $renameTest.Snapshot = $corrupt; $renameTest.LoseOther = $true
        Assert-RenameFailure { Repair-DotfilesEmacsTaskbarLinkRename -Baseline $baseline -ExpectedTargetPath $target } 'Unexpected persistent pin change'
        if ($renameTest.Calls -ne 2) { throw 'Recovery did not send exactly one scoped notification.' }
        Write-Host 'PASS: baseline-bound Doom safe-save rename recovery, WhatIf, no-op, identity/target guards and unrelated pin preservation'
    } finally {
        $env:APPDATA = $previousAppData
        Remove-Item -LiteralPath $fixture -Recurse -Force
    }
}
