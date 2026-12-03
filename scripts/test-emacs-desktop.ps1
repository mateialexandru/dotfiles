#Requires -Version 7.3
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\emacs-desktop.ps1"
$work = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-desktop-test-$([guid]::NewGuid().ToString('N'))"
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
    $shellTest = @{ Stale = $false; Stops = 0; Owner = $true }
    function Get-DotfilesEmacsTaskbarState {
        [pscustomobject]@{ ShellProcessId = 876543; Stale = $shellTest.Stale }
    }
    function Get-DotfilesTaskbarProcessId { if ($shellTest.Stale) { 876543 } else { 876544 } }
    function Get-CimInstance {
        param($ClassName, $Filter, $Property, $ErrorAction)
        if ($ClassName -ne 'Win32_Process' -or $Filter -ne 'ProcessId = 876543' -or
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
        [pscustomobject]@{ ReturnValue = 0; Sid = $(if ($shellTest.Owner) {
            [Security.Principal.WindowsIdentity]::GetCurrent().User.Value
        } else { 'S-1-0-0' }) }
    }
    function Stop-Process {
        param($Id, [switch]$Force, $ErrorAction)
        if ($Id -ne 876543 -or -not $Force -or $ErrorAction -ne 'Stop') { throw 'Unexpected process termination.' }
        $shellTest.Stops++
        $shellTest.Stale = $false
    }
    function Start-Process { throw 'An already-restored Explorer shell must not be started again.' }
    Repair-DotfilesEmacsTaskbar
    if ($shellTest.Stops) { throw 'A current pin must not restart Explorer.' }
    $shellTest.Stale = $true
    Repair-DotfilesEmacsTaskbar -WhatIf
    if ($shellTest.Stops) { throw 'WhatIf must not restart Explorer.' }
    Repair-DotfilesEmacsTaskbar
    Repair-DotfilesEmacsTaskbar
    if ($shellTest.Stops -ne 1) { throw 'A stale pin must refresh only once; repeated reconciliation must be a no-op.' }
    $shellTest.Stale = $true
    $shellTest.Owner = $false
    $failed = $false
    try { Repair-DotfilesEmacsTaskbar } catch {
        if ($_.ToString() -notmatch 'outside the current user') { throw }
        $failed = $true
    }
    if (-not $failed -or $shellTest.Stops -ne 1) { throw 'An Explorer process owned by someone else must be left alone.' }
    Write-Host 'PASS: taskbar refresh is guarded, supports WhatIf, and leaves unchanged pins and other users alone'
}
