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
        private struct MouseInput {
            public int X, Y;
            public uint Data, Flags, Time;
            public UIntPtr Extra;
        }
        [StructLayout(LayoutKind.Sequential)]
        private struct KeyboardInput {
            public ushort Key, Scan;
            public uint Flags, Time;
            public UIntPtr Extra;
        }
        [StructLayout(LayoutKind.Explicit)]
        private struct InputData {
            [FieldOffset(0)] public MouseInput Mouse;
            [FieldOffset(0)] public KeyboardInput Keyboard;
        }
        [StructLayout(LayoutKind.Sequential)]
        private struct Input { public uint Type; public InputData Data; }
        [DllImport("user32.dll", SetLastError = true)]
        private static extern uint SendInput(uint count, Input[] input, int size);
        [DllImport("user32.dll")] private static extern short GetAsyncKeyState(int key);
        [DllImport("user32.dll")] private static extern int GetSystemMetrics(int index);
        [DllImport("user32.dll")] private static extern IntPtr SetThreadDpiAwarenessContext(IntPtr context);
        [StructLayout(LayoutKind.Sequential)] private struct Point { public int X, Y; }
        [DllImport("user32.dll")] private static extern bool GetCursorPos(out Point point);
        [DllImport("shlwapi.dll", CharSet = CharSet.Unicode, PreserveSig = false)]
        private static extern void SHLoadIndirectString(string source, StringBuilder output, uint capacity, IntPtr reserved);
        public static string ShellString(int resource) {
            var value = new StringBuilder(512);
            SHLoadIndirectString("@" + Environment.GetFolderPath(Environment.SpecialFolder.System) +
                "\\shell32.dll,-" + resource, value, (uint)value.Capacity, IntPtr.Zero);
            return value.ToString().Replace("&", "");
        }
        private static void Mouse(int x, int y, uint flags) {
            int left = GetSystemMetrics(76), top = GetSystemMetrics(77);
            int width = GetSystemMetrics(78), height = GetSystemMetrics(79);
            if (width <= 1 || height <= 1) throw new InvalidOperationException("Desktop bounds are unavailable.");
            var input = new[] { new Input { Type = 0, Data = new InputData { Mouse = new MouseInput {
                X = (int)(((long)x - left) * 65535 / (width - 1)),
                Y = (int)(((long)y - top) * 65535 / (height - 1)),
                Flags = 0xC001u | flags
            } } } };
            if (SendInput(1, input, Marshal.SizeOf(typeof(Input))) != 1)
                throw new Win32Exception(Marshal.GetLastWin32Error(), "Windows rejected taskbar pointer input.");
        }
        public static void DragTaskbarButton(int fromX, int fromY, int toX, int toY) {
            foreach (int key in new[] { 1, 2, 0x10, 0x11, 0x12, 0x5B, 0x5C })
                if ((GetAsyncKeyState(key) & 0x8000) != 0)
                    throw new InvalidOperationException("Release mouse buttons and modifier keys before taskbar reconciliation.");
            var previousDpi = SetThreadDpiAwarenessContext(new IntPtr(-4));
            Point previous = new Point();
            bool restoreCursor = false;
            try {
                if (!GetCursorPos(out previous)) throw new Win32Exception();
                restoreCursor = true;
                Mouse(fromX, fromY, 0);
                Mouse(fromX, fromY, 2);
                System.Threading.Thread.Sleep(120);
                for (int step = 1; step <= 8; step++) {
                    Mouse(fromX + (toX - fromX) * step / 8, fromY + (toY - fromY) * step / 8, 0);
                    System.Threading.Thread.Sleep(60);
                }
            } finally {
                try { Mouse(toX, toY, 4); if (restoreCursor) Mouse(previous.X, previous.Y, 0); }
                finally { SetThreadDpiAwarenessContext(previousDpi); }
            }
        }
        public static void SendKeyChord(ushort[] keys) {
            foreach (int modifier in new[] { 0x10, 0x11, 0x12, 0x5B, 0x5C })
                if ((GetAsyncKeyState(modifier) & 0x8000) != 0)
                    throw new InvalidOperationException("Release modifier keys before taskbar reconciliation.");
            var input = new Input[keys.Length * 2];
            for (int i = 0; i < keys.Length; i++) {
                input[i] = new Input { Type = 1, Data = new InputData { Keyboard = new KeyboardInput { Key = keys[i] } } };
                input[input.Length - 1 - i] = new Input { Type = 1, Data = new InputData { Keyboard = new KeyboardInput { Key = keys[i], Flags = 2 } } };
            }
            int size = Marshal.SizeOf(typeof(Input));
            if (SendInput((uint)input.Length, input, size) != input.Length) {
                var releases = new Input[keys.Length];
                Array.Copy(input, keys.Length, releases, 0, releases.Length);
                SendInput((uint)releases.Length, releases, size);
                throw new Win32Exception(Marshal.GetLastWin32Error(), "Windows rejected taskbar keyboard input.");
            }
        }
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
        // Only the read-only vtable prefix is declared. Never expose Modify/PinShellLink.
        [ComImport, Guid("0DD79AE2-D156-45D4-9EEB-3B549769E940"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
        private interface IPinnedList3 {
            [PreserveSig] int EnumObjects(out IEnumFullIDList items);
        }
        [ComImport, Guid("D0191542-7954-4908-BC06-B2360BBE45BA"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
        private interface IEnumFullIDList {
            [PreserveSig] int Next(uint count, out IntPtr item, out uint fetched);
        }
        [DllImport("shell32.dll", PreserveSig = false)]
        private static extern void SHGetNameFromIDList(IntPtr item, uint nameType, out IntPtr name);
        [DllImport("shell32.dll", PreserveSig = false)]
        private static extern void SHGetPropertyStoreFromIDList(IntPtr item, uint flags, ref Guid iid, out IPropertyStore store);
        public sealed class TaskbarPin {
            public string ParsingName { get; set; }
            public string AppId { get; set; }
        }
        private static string PinName(IntPtr item) {
            IntPtr name = IntPtr.Zero;
            try {
                SHGetNameFromIDList(item, 0x80028000, out name);
                return Marshal.PtrToStringUni(name);
            } finally { if (name != IntPtr.Zero) Marshal.FreeCoTaskMem(name); }
        }
        private static void VisitTaskbarPins(Action<IntPtr> visit) {
            object instance = null;
            IEnumFullIDList items = null;
            try {
                instance = Activator.CreateInstance(Type.GetTypeFromCLSID(new Guid("90AA3A4E-1CBA-4233-B8BB-535773D48449"), true));
                var list = (IPinnedList3)instance;
                Marshal.ThrowExceptionForHR(list.EnumObjects(out items));
                if (items == null) throw new InvalidOperationException("The shell did not expose its persistent pin list.");
                int count = 0;
                while (true) {
                    IntPtr item;
                    uint fetched;
                    int status = items.Next(1, out item, out fetched);
                    Marshal.ThrowExceptionForHR(status);
                    if (status == 1 && fetched == 0) break;
                    if (status != 0 || fetched != 1 || item == IntPtr.Zero)
                        throw new InvalidOperationException("Incomplete persistent taskbar pin enumeration.");
                    try { visit(item); }
                    finally { Marshal.FreeCoTaskMem(item); }
                    if (++count > 256) throw new InvalidOperationException("Unexpected persistent taskbar pin count.");
                }
            } finally {
                if (items != null) Marshal.FinalReleaseComObject(items);
                if (instance != null) Marshal.FinalReleaseComObject(instance);
            }
        }
        public static TaskbarPin[] GetTaskbarPins() {
            var result = new List<TaskbarPin>();
            VisitTaskbarPins(item => {
                IPropertyStore store = null;
                try {
                    var iid = typeof(IPropertyStore).GUID;
                    SHGetPropertyStoreFromIDList(item, 0, ref iid, out store);
                    result.Add(new TaskbarPin { ParsingName = PinName(item), AppId = Read(store, 5) });
                } finally { if (store != null) Marshal.FinalReleaseComObject(store); }
            });
            return result.ToArray();
        }
        [DllImport("shell32.dll", CharSet = CharSet.Unicode)]
        private static extern void SHChangeNotify(uint change, uint flags, string first, string second);
        public static void NotifyPinnedShortcutRenamed(string temporary, string original, uint shellProcessId) {
            if (GetTaskbarProcessId() != shellProcessId || System.IO.File.Exists(temporary) ||
                !System.IO.File.Exists(original) || GetShortcutAppId(original) != "Dotfiles.DoomEmacs")
                throw new InvalidOperationException("The known Doom rename recovery target changed.");
            bool found = false;
            VisitTaskbarPins(item => {
                if (!String.Equals(PinName(item), temporary, StringComparison.Ordinal)) return;
                if (found) throw new InvalidOperationException("The renamed Doom pin is ambiguous.");
                found = true;
            });
            if (!found) throw new InvalidOperationException("The exact renamed Doom pin no longer exists.");
            if (GetTaskbarProcessId() != shellProcessId)
                throw new InvalidOperationException("Explorer changed before the Doom rename notification.");
            // Taskband remaps this safe-save alias on PATHW notifications, not the stale PIDL form.
            SHChangeNotify(0x00000001, 0x00001005, temporary, original);
        }
        [DllImport("shell32.dll", CharSet = CharSet.Unicode, PreserveSig = false)]
        private static extern void SHGetPropertyStoreFromParsingName(string path, IntPtr context,
            uint flags, ref Guid iid, out IPropertyStore store);
        [DllImport("shell32.dll", PreserveSig = false)]
        private static extern void SHGetPropertyStoreForWindow(IntPtr window, ref Guid iid, out IPropertyStore store);
        [DllImport("ole32.dll")] private static extern int PropVariantClear(ref PropVariant value);
        [DllImport("shell32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
        private static extern IntPtr CommandLineToArgvW(string command, out int count);
        [DllImport("kernel32.dll")] private static extern IntPtr LocalFree(IntPtr memory);
        public static string[] ParseArguments(string arguments) {
            int count;
            var memory = CommandLineToArgvW("emacs " + arguments, out count);
            if (memory == IntPtr.Zero) throw new Win32Exception();
            try {
                var result = new string[count - 1];
                for (int i = 1; i < count; i++)
                    result[i - 1] = Marshal.PtrToStringUni(Marshal.ReadIntPtr(memory, i * IntPtr.Size));
                return result;
            } finally { LocalFree(memory); }
        }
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
        public static string[] GetShortcutIdentity(string path) {
            var store = Shortcut(path, false);
            try { return new[] { Read(store, 5), Read(store, 2), Read(store, 3), Read(store, 4) }; }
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
        public static void NotifyShortcutDeleted(string path) {
            SHChangeNotify(0x00000004, 0x00001005, path, IntPtr.Zero);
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

function Get-DotfilesPersistentTaskbarPin {
    try { [Dotfiles.EmacsDesktop]::GetTaskbarPins() }
    catch { throw "Persistent taskbar pin inspection is unavailable; refusing taskbar changes. $($_.Exception.Message)" }
}

function Get-DotfilesTaskbarPinSignature {
    param([AllowEmptyCollection()][object[]]$Pins)
    ConvertTo-Json -InputObject @($Pins | Select-Object ParsingName, AppId) -Compress
}

function Get-DotfilesTaskbarPinSnapshot {
    $processId = Get-DotfilesTaskbarProcessId
    if (-not $processId) { throw 'An interactive Explorer taskbar is required to inspect persistent pins.' }
    $pins = @(Get-DotfilesPersistentTaskbarPin)
    if (@($pins | Where-Object { -not $_.ParsingName }).Count -or
        @($pins.ParsingName | Select-Object -Unique).Count -ne $pins.Count) {
        throw 'Persistent taskbar pin identities are missing or ambiguous; refusing taskbar changes.'
    }
    $confirmed = @(Get-DotfilesPersistentTaskbarPin)
    if ($processId -ne (Get-DotfilesTaskbarProcessId) -or
        (Get-DotfilesTaskbarPinSignature $pins) -cne (Get-DotfilesTaskbarPinSignature $confirmed)) {
        throw 'Persistent taskbar pins changed during inspection; refusing taskbar changes.'
    }
    [pscustomobject]@{ ProcessId = $processId; Pins = $pins }
}

function Assert-DotfilesTaskbarPinLink {
    param($Snapshot)
    if (@($Snapshot.Pins | Where-Object { $_.ParsingName -match '\.lnk~RF[0-9A-Fa-f]{6}\.TMP$' }).Count) {
        throw 'A persistent taskbar pin references a safe-save temporary shortcut; refusing shell input or refresh. Recover only against its exact known baseline.'
    }
}

function Assert-DotfilesTaskbarPinsPreserved {
    param($Before, $After, [switch]$AllowDoomChange, [switch]$AllowShellChange)
    if (-not $AllowShellChange -and $Before.ProcessId -ne $After.ProcessId) {
        throw 'Explorer changed during taskbar reconciliation; no completion receipt saved.'
    }
    $expected = @($Before.Pins)
    $actual = @($After.Pins)
    if ($AllowDoomChange) {
        $expected = @($expected | Where-Object AppId -CNE 'Dotfiles.DoomEmacs')
        $actual = @($actual | Where-Object AppId -CNE 'Dotfiles.DoomEmacs')
    }
    if ((Get-DotfilesTaskbarPinSignature $expected) -cne (Get-DotfilesTaskbarPinSignature $actual)) {
        throw 'Persistent taskbar pin membership or order changed unexpectedly; no completion receipt saved. No pins will be restored or replaced.'
    }
}

function Get-DotfilesEmacsTaskbarLinkIdentity {
    param([string]$Path)
    $appId = [Dotfiles.EmacsDesktop]::GetShortcutAppId($Path)
    $shell = New-Object -ComObject WScript.Shell
    try {
        $link = $shell.CreateShortcut($Path)
        try { [pscustomobject]@{ AppId = $appId; TargetPath = $link.TargetPath } }
        finally { [void][Runtime.InteropServices.Marshal]::FinalReleaseComObject($link) }
    } finally { [void][Runtime.InteropServices.Marshal]::FinalReleaseComObject($shell) }
}

function Invoke-DotfilesEmacsTaskbarRenameNotification {
    param([string]$TemporaryPath, [string]$OriginalPath, [uint32]$ShellProcessId)
    [Dotfiles.EmacsDesktop]::NotifyPinnedShortcutRenamed($TemporaryPath, $OriginalPath, $ShellProcessId)
}

function Repair-DotfilesEmacsTaskbarLinkRename {
    [CmdletBinding(SupportsShouldProcess)]
    param([Parameter(Mandatory)]$Baseline, [Parameter(Mandatory)][string]$ExpectedTargetPath)
    $managed = @($Baseline.Pins | Where-Object AppId -CEQ 'Dotfiles.DoomEmacs')
    if ($managed.Count -ne 1 -or -not $Baseline.ProcessId) { throw 'Rename recovery requires an exact baseline containing one known Doom pin.' }
    $original = $managed[0].ParsingName
    $directory = Join-Path $env:APPDATA 'Microsoft\Internet Explorer\Quick Launch\User Pinned\TaskBar'
    if ((Split-Path $original -Parent) -ine $directory -or
        (Split-Path $original -Leaf) -notmatch '^Doom Emacs(?: \(\d+\))?\.lnk$' -or
        -not (Test-Path -LiteralPath $original -PathType Leaf) -or
        (Split-Path $ExpectedTargetPath -Leaf) -ine 'doom-launcher.exe' -or
        -not (Test-Path -LiteralPath $ExpectedTargetPath -PathType Leaf)) {
        throw 'Rename recovery requires the known existing current-user Doom shortcut and native launcher.'
    }
    $identity = Get-DotfilesEmacsTaskbarLinkIdentity $original
    if ($identity.AppId -cne 'Dotfiles.DoomEmacs' -or $identity.TargetPath -ine $ExpectedTargetPath) {
        throw 'The known Doom shortcut does not target the approved native launcher; refusing rename notification.'
    }
    $before = Get-DotfilesTaskbarPinSnapshot
    if ($before.ProcessId -ne $Baseline.ProcessId -or $before.Pins.Count -ne $Baseline.Pins.Count) {
        throw 'Explorer or baseline pin membership changed; refusing rename recovery.'
    }
    $expectedSignature = Get-DotfilesTaskbarPinSignature $Baseline.Pins
    if ((Get-DotfilesTaskbarPinSignature $before.Pins) -ceq $expectedSignature) {
        Write-Host 'Already current: known Doom shortcut pin identity (no rename notification).' -ForegroundColor Gray
        return
    }
    $index = 0
    while ($Baseline.Pins[$index].ParsingName -cne $original) { $index++ }
    $temporary = $before.Pins[$index].ParsingName
    if ($temporary -cnotmatch ('^' + [regex]::Escape($original) + '~RF[0-9A-Fa-f]{6}\.TMP$') -or
        ($before.Pins[$index].AppId -and $before.Pins[$index].AppId -cne 'Dotfiles.DoomEmacs') -or
        (Test-Path -LiteralPath $temporary)) {
        throw 'The current pin is not the exact missing safe-save rename of the baseline Doom shortcut; refusing recovery.'
    }
    $projected = @(for ($i = 0; $i -lt $before.Pins.Count; $i++) {
        if ($i -eq $index) { $managed[0] } else { $before.Pins[$i] }
    })
    if ((Get-DotfilesTaskbarPinSignature $projected) -cne $expectedSignature) {
        throw 'Unrelated persistent pins or order differ from the baseline; refusing rename recovery.'
    }
    if (-not $PSCmdlet.ShouldProcess($original, 'Notify Explorer of the exact known Doom safe-save rename back to its original shortcut')) { return }
    Assert-DotfilesTaskbarPinsPreserved -Before $before -After (Get-DotfilesTaskbarPinSnapshot)
    $identity = Get-DotfilesEmacsTaskbarLinkIdentity $original
    if ($identity.AppId -cne 'Dotfiles.DoomEmacs' -or $identity.TargetPath -ine $ExpectedTargetPath -or
        (Test-Path -LiteralPath $temporary) -or -not (Test-Path -LiteralPath $original -PathType Leaf)) {
        throw 'The known Doom rename recovery target changed; refusing notification.'
    }
    Invoke-DotfilesEmacsTaskbarRenameNotification -TemporaryPath $temporary -OriginalPath $original -ShellProcessId $before.ProcessId
    $timer = [Diagnostics.Stopwatch]::StartNew()
    do {
        $after = Get-DotfilesTaskbarPinSnapshot
        if ($after.ProcessId -ne $before.ProcessId) { throw 'Explorer changed during rename recovery; no success recorded.' }
        $signature = Get-DotfilesTaskbarPinSignature $after.Pins
        if ($signature -ceq $expectedSignature) {
            Write-Host 'Known Doom pin rename recovered; complete persistent baseline and order verified.' -ForegroundColor Green
            return
        }
        if ($signature -cne (Get-DotfilesTaskbarPinSignature $before.Pins)) {
            throw 'Unexpected persistent pin change during rename recovery; no pins will be restored or replaced.'
        }
        Start-Sleep -Milliseconds 100
    } while ($timer.ElapsedMilliseconds -lt 5000)
    throw 'The targeted rename notification did not restore the known Doom pin; refusing pin/unpin or shell restart fallback.'
}

function Get-DotfilesEmacsTaskbarButtonState {
    param([string]$Name, [string]$AutomationId, [int]$ShellProcessId, [string]$AppId = 'Dotfiles.DoomEmacs')
    if ($AutomationId -cne "Appid: $AppId" -and
        $Name -notmatch '^Doom Emacs(?: \(\d+\))?(?: -|$)') { return }
    [pscustomobject]@{
        ShellProcessId = $ShellProcessId
        AppId = $AutomationId
        Name = $Name
        Stale = $AutomationId -cne "Appid: $AppId"
    }
}

function Get-DotfilesEmacsTaskbarFingerprint {
    . "$PSScriptRoot\install-state.ps1"
    $directory = Join-Path $env:APPDATA 'Microsoft\Internet Explorer\Quick Launch\User Pinned\TaskBar'
    if (-not (Test-Path -LiteralPath $directory -PathType Container)) { return }
    $values = @('doom-taskbar-cache-1')
    $shell = New-Object -ComObject WScript.Shell
    try {
        foreach ($file in Get-ChildItem -LiteralPath $directory -Filter '*.lnk' -File | Sort-Object Name) {
            $identity = [Dotfiles.EmacsDesktop]::GetShortcutIdentity($file.FullName)
            if ($identity[0] -cne 'Dotfiles.DoomEmacs') { continue }
            $link = $shell.CreateShortcut($file.FullName)
            try {
                $values += @($file.FullName, $link.TargetPath, $link.Arguments, $link.IconLocation) + $identity
            } finally { [void][Runtime.InteropServices.Marshal]::FinalReleaseComObject($link) }
        }
    } finally { [void][Runtime.InteropServices.Marshal]::FinalReleaseComObject($shell) }
    if ($values.Count -eq 1) { return }
    Get-DotfilesInstallFingerprint -Values $values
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
        Get-DotfilesEmacsTaskbarButtonState -Name $button.Current.Name -AutomationId $button.Current.AutomationId `
            -ShellProcessId $bar.Current.ProcessId -AppId $AppId
    }
}

function Repair-DotfilesEmacsTaskbar {
    [CmdletBinding(SupportsShouldProcess)]
    param([string]$StatePath = (Join-Path $env:LOCALAPPDATA 'dotfiles\install-state\doom-taskbar-cache.json'))
    . "$PSScriptRoot\install-state.ps1"
    $pinsBefore = Get-DotfilesTaskbarPinSnapshot
    Assert-DotfilesTaskbarPinLink $pinsBefore
    $state = @(Get-DotfilesEmacsTaskbarState)
    $fingerprint = Get-DotfilesEmacsTaskbarFingerprint
    $managedPins = @($pinsBefore.Pins | Where-Object AppId -CEQ 'Dotfiles.DoomEmacs')
    if (-not $managedPins.Count) {
        Write-Host 'No persistent managed Doom taskbar pin to refresh.' -ForegroundColor Gray
        return
    }
    if ($managedPins.Count -ne 1 -or -not $fingerprint) { throw 'The persistent Doom pin or its managed metadata is ambiguous; refusing Explorer refresh.' }
    if (-not $state.Count) { throw 'Managed Doom pins exist, but their taskbar buttons could not be inspected; cache health is unknown.' }
    $receipt = if (Test-Path -LiteralPath $StatePath -PathType Leaf) {
        Get-Content -LiteralPath $StatePath -Raw -ErrorAction Stop | ConvertFrom-Json
    }
    $explorerProcessIds = @($state.ShellProcessId | Sort-Object -Unique)
    if (-not @($state | Where-Object Stale).Count -and $receipt -and
        $receipt.fingerprint -ceq $fingerprint -and $receipt.processId -eq (Get-DotfilesTaskbarProcessId)) {
        Write-Host 'Already current: Doom taskbar cache (Explorer not restarted).' -ForegroundColor Gray
        return
    }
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
    if (-not $PSCmdlet.ShouldProcess("Explorer PID $explorerProcessId", 'Restart shell to refresh the Doom taskbar identity and icon cache')) { return }
    Assert-DotfilesTaskbarPinsPreserved -Before $pinsBefore -After (Get-DotfilesTaskbarPinSnapshot)
    Write-Host 'Refreshing Explorer for the Doom pin; Emacs and other applications stay running.' -ForegroundColor Yellow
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
        if ($state.Count -and -not @($state | Where-Object Stale).Count -and
            @($state | Where-Object ShellProcessId -NE $currentId).Count -eq 0) {
            $fingerprint = Get-DotfilesEmacsTaskbarFingerprint
            if (-not $fingerprint) { throw 'Managed Doom pins disappeared during refresh; no cache receipt saved.' }
            $pinsAfter = Get-DotfilesTaskbarPinSnapshot
            if ($pinsAfter.ProcessId -ne $currentId) { throw 'Explorer changed again during refresh; no cache receipt saved.' }
            Assert-DotfilesTaskbarPinsPreserved -Before $pinsBefore -After $pinsAfter -AllowShellChange
            [void](Set-DotfilesInstallContent -Path $StatePath -Content (
                @{ fingerprint = $fingerprint; processId = $currentId;
                    pins = Get-DotfilesTaskbarPinSignature $pinsAfter.Pins } | ConvertTo-Json))
            Write-Host 'Doom taskbar identity and icon cache reloaded.' -ForegroundColor Green
            return
        }
        Start-Sleep -Milliseconds 500
    } while ($timer.Elapsed.TotalSeconds -lt 30)
    throw 'Explorer refreshed, but the Doom taskbar pin still has a stale identity; taskbar repair is incomplete.'
}
