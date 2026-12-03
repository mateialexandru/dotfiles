#Requires -Version 7.3
if (-not ('Dotfiles.EmacsDesktop' -as [type])) {
    Add-Type @'
using System;
using System.ComponentModel;
using System.Collections.Generic;
using System.Runtime.InteropServices;
using System.Text;
namespace Dotfiles {
    public static class EmacsDesktop {
        [StructLayout(LayoutKind.Sequential)]
        private struct PropertyKey {
            public Guid Format;
            public uint Id;
            public PropertyKey(uint id) { Format = new Guid("9F4C2855-9F79-4B39-A8D0-E1D42DE1D5F3"); Id = id; }
        }
        [StructLayout(LayoutKind.Explicit, Size = 24)]
        private struct PropVariant {
            [FieldOffset(0)] public ushort Type;
            [FieldOffset(8)] public IntPtr Text;
        }
        [ComImport, Guid("886D8EEB-8CF2-4446-8D02-CDBA1DBDCF99"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
        private interface IPropertyStore {
            void GetCount(out uint count);
            void GetAt(uint index, out PropertyKey key);
            void GetValue(ref PropertyKey key, out PropVariant value);
            void SetValue(ref PropertyKey key, ref PropVariant value);
            void Commit();
        }
        [DllImport("shell32.dll", CharSet = CharSet.Unicode, PreserveSig = false)]
        private static extern void SHGetPropertyStoreFromParsingName(string path, IntPtr context,
            uint flags, ref Guid iid, out IPropertyStore store);
        [DllImport("shell32.dll", PreserveSig = false)]
        private static extern void SHGetPropertyStoreForWindow(IntPtr window, ref Guid iid, out IPropertyStore store);
        [DllImport("ole32.dll")] private static extern int PropVariantClear(ref PropVariant value);
        [DllImport("user32.dll")] private static extern uint GetWindowThreadProcessId(IntPtr window, out uint pid);
        [DllImport("user32.dll", CharSet = CharSet.Unicode)]
        private static extern int GetClassName(IntPtr window, StringBuilder name, int capacity);
        [DllImport("user32.dll", CharSet = CharSet.Unicode)]
        private static extern IntPtr FindWindow(string cls, string name);
        public static uint GetTaskbarProcessId() {
            uint owner;
            GetWindowThreadProcessId(FindWindow("Shell_TrayWnd", null), out owner);
            return owner;
        }
        private delegate bool WindowCallback(IntPtr window, IntPtr data);
        [DllImport("user32.dll")] private static extern bool EnumWindows(WindowCallback callback, IntPtr data);
        [DllImport("shell32.dll", CharSet = CharSet.Unicode)]
        private static extern void SHChangeNotify(uint change, uint flags, string path, IntPtr second);

        private static IPropertyStore Shortcut(string path, bool write) {
            var iid = typeof(IPropertyStore).GUID;
            IPropertyStore store;
            SHGetPropertyStoreFromParsingName(path, IntPtr.Zero, write ? 2u : 0u, ref iid, out store);
            return store;
        }

        private static IPropertyStore Window(IntPtr window) {
            var iid = typeof(IPropertyStore).GUID;
            IPropertyStore store;
            SHGetPropertyStoreForWindow(window, ref iid, out store);
            return store;
        }
        private static string Read(IPropertyStore store, uint id) {
            var key = new PropertyKey(id);
            PropVariant value;
            store.GetValue(ref key, out value);
            try { return value.Type == 31 ? Marshal.PtrToStringUni(value.Text) : null; }
            finally { PropVariantClear(ref value); }
        }
        private static bool Write(IPropertyStore store, uint id, string text) {
            if (Read(store, id) == text) return false;
            var key = new PropertyKey(id);
            var value = new PropVariant { Type = 31, Text = Marshal.StringToCoTaskMemUni(text) };
            try { store.SetValue(ref key, ref value); }
            finally { PropVariantClear(ref value); }
            return true;
        }
        public static string GetShortcutAppId(string path) {
            var store = Shortcut(path, false);
            try { return Read(store, 5); }
            finally { Marshal.FinalReleaseComObject(store); }
        }
        public static void SetShortcutAppId(string path, string appId) {
            var store = Shortcut(path, true);
            try { if (Write(store, 5, appId)) store.Commit(); }
            finally { Marshal.FinalReleaseComObject(store); }
        }
        private static bool WriteIdentity(IPropertyStore store, string appId, string command, string icon) {
            bool changed = Write(store, 2, command);
            changed |= Write(store, 3, icon);
            changed |= Write(store, 4, "Doom Emacs");
            changed |= Write(store, 5, appId);
            return changed;
        }
        public static bool SetShortcutIdentity(string path, string appId, string command, string icon) {
            var store = Shortcut(path, true);
            try {
                bool changed = WriteIdentity(store, appId, command, icon);
                if (changed) store.Commit();
                return changed;
            } finally { Marshal.FinalReleaseComObject(store); }
        }
        public static void NotifyShortcutChanged(string path) {
            SHChangeNotify(0x00002000, 0x00001005, path, IntPtr.Zero);
        }
        public static string GetWindowAppId(IntPtr window) {
            var store = Window(window);
            try { return Read(store, 5); }
            finally { Marshal.FinalReleaseComObject(store); }
        }
        public static string[] GetWindowIdentity(IntPtr window) {
            var store = Window(window);
            try { return new[] { Read(store, 5), Read(store, 2), Read(store, 3), Read(store, 4) }; }
            finally { Marshal.FinalReleaseComObject(store); }
        }
        public static IntPtr[] GetEmacsWindows(uint processId) {
            var windows = new List<IntPtr>();
            WindowCallback callback = (window, data) => {
                uint owner;
                GetWindowThreadProcessId(window, out owner);
                if (owner == processId) {
                    var name = new StringBuilder(256);
                    GetClassName(window, name, name.Capacity);
                    if (name.ToString() == "Emacs") windows.Add(window);
                }
                return true;
            };
            if (!EnumWindows(callback, IntPtr.Zero)) throw new Win32Exception();
            return windows.ToArray();
        }
        public static bool SetWindowIdentity(IntPtr window, uint processId, string appId, string command, string icon) {
            uint owner;
            if (GetWindowThreadProcessId(window, out owner) == 0) throw new Win32Exception();
            var name = new StringBuilder(256);
            GetClassName(window, name, name.Capacity);
            if (owner != processId || name.ToString() != "Emacs")
                throw new InvalidOperationException("Window does not belong to the requested Emacs process.");
            var store = Window(window);
            try {
                return WriteIdentity(store, appId, command, icon);
            } finally { Marshal.FinalReleaseComObject(store); }
        }
    }
}
'@
}

function Get-DotfilesTaskbarProcessId {
    [Dotfiles.EmacsDesktop]::GetTaskbarProcessId()
}

function Get-DotfilesEmacsTaskbarState {
    param([string]$AppId = 'Dotfiles.DoomEmacs')
    Add-Type -AssemblyName UIAutomationClient
    Add-Type -AssemblyName UIAutomationTypes
    $root = [System.Windows.Automation.AutomationElement]::RootElement
    $condition = [System.Windows.Automation.PropertyCondition]::new(
        [System.Windows.Automation.AutomationElement]::ClassNameProperty, 'Shell_TrayWnd')
    $bar = $root.FindFirst([System.Windows.Automation.TreeScope]::Children, $condition)
    if (-not $bar) { return }
    $buttons = $bar.FindAll([System.Windows.Automation.TreeScope]::Descendants,
        [System.Windows.Automation.PropertyCondition]::new(
            [System.Windows.Automation.AutomationElement]::ControlTypeProperty,
            [System.Windows.Automation.ControlType]::Button))
    foreach ($button in $buttons) {
        if ($button.Current.Name -notmatch '^Doom Emacs(?: -|$)') { continue }
        [pscustomobject]@{
            ShellProcessId = $bar.Current.ProcessId
            AppId = $button.Current.AutomationId
            Stale = $button.Current.AutomationId -cne "Appid: $AppId"
        }
    }
}

function Repair-DotfilesEmacsTaskbar {
    [CmdletBinding(SupportsShouldProcess)]
    param()
    $stale = @(Get-DotfilesEmacsTaskbarState | Where-Object Stale)
    if (-not $stale.Count) {
        Write-Host 'Already current: Doom taskbar cache (Explorer not restarted).' -ForegroundColor Gray
        return
    }
    $explorerProcessIds = @($stale.ShellProcessId | Sort-Object -Unique)
    if ($explorerProcessIds.Count -ne 1 -or $explorerProcessIds[0] -ne (Get-DotfilesTaskbarProcessId)) {
        throw 'Cannot identify one current Explorer shell for the stale Doom taskbar pin.'
    }
    $explorerProcessId = [int]$explorerProcessIds[0]
    $process = Get-CimInstance Win32_Process -Filter "ProcessId = $explorerProcessId" `
        -Property ProcessId, ExecutablePath, SessionId -ErrorAction Stop
    $owner = Invoke-CimMethod -InputObject $process -MethodName GetOwnerSid -ErrorAction Stop
    if ($process.ExecutablePath -ne (Join-Path $env:WINDIR 'explorer.exe') -or
        $process.SessionId -ne [Diagnostics.Process]::GetCurrentProcess().SessionId -or
        $owner.ReturnValue -ne 0 -or $owner.Sid -ne [Security.Principal.WindowsIdentity]::GetCurrent().User.Value) {
        throw 'Refusing to restart an Explorer process outside the current user and interactive session.'
    }
    if (-not $PSCmdlet.ShouldProcess("Explorer PID $explorerProcessId", 'Restart shell to refresh the stale Doom taskbar pin')) { return }
    Write-Host 'Refreshing Explorer for the stale Doom pin; Emacs and other applications stay running.' -ForegroundColor Yellow
    Stop-Process -Id $explorerProcessId -Force -ErrorAction Stop
    $timer = [Diagnostics.Stopwatch]::StartNew()
    $started = $false
    do {
        $currentId = Get-DotfilesTaskbarProcessId
        if ($currentId -and $currentId -ne $explorerProcessId) { break }
        if (-not $started -and $timer.Elapsed.TotalSeconds -ge 5) {
            Start-Process -FilePath (Join-Path $env:WINDIR 'explorer.exe')
            $started = $true
        }
        Start-Sleep -Milliseconds 250
    } while ($timer.Elapsed.TotalSeconds -lt 20)
    if (-not $currentId -or $currentId -eq $explorerProcessId) { throw 'Explorer did not restore its taskbar after refresh.' }
    do {
        $state = @(Get-DotfilesEmacsTaskbarState)
        if ($state.Count -and -not @($state | Where-Object Stale).Count) {
            Write-Host 'Doom taskbar cache now matches the managed application identity.' -ForegroundColor Green
            return
        }
        Start-Sleep -Milliseconds 500
    } while ($timer.Elapsed.TotalSeconds -lt 30)
    throw 'Explorer refreshed, but the Doom taskbar pin still has a stale identity; taskbar repair is incomplete.'
}
