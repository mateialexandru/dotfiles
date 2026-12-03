#Requires -Version 7.3
if (-not ('DotfilesFonts' -as [type])) {
    Add-Type @'
using System;
using System.Collections.Generic;
using System.ComponentModel;
using System.Runtime.InteropServices;
public static class DotfilesFonts {
    [StructLayout(LayoutKind.Sequential, CharSet = System.Runtime.InteropServices.CharSet.Unicode)]
    private struct LogFont {
        public int Height, Width, Escapement, Orientation, Weight;
        public byte Italic, Underline, StrikeOut, CharSet, OutPrecision, ClipPrecision, Quality, PitchAndFamily;
        [MarshalAs(UnmanagedType.ByValTStr, SizeConst = 32)] public string FaceName;
    }
    private delegate int FontCallback(IntPtr font, IntPtr metric, uint type, IntPtr data);
    [DllImport("user32.dll")] private static extern IntPtr GetDC(IntPtr window);
    [DllImport("user32.dll")] private static extern int ReleaseDC(IntPtr window, IntPtr dc);
    [DllImport("gdi32.dll", CharSet = CharSet.Unicode)]
    private static extern int EnumFontFamiliesEx(IntPtr dc, ref LogFont font, FontCallback callback,
        IntPtr data, uint flags);
    [DllImport("gdi32.dll", CharSet = CharSet.Unicode)]
    public static extern int AddFontResource(string path);
    [DllImport("user32.dll", CharSet = CharSet.Unicode)]
    public static extern IntPtr SendMessageTimeout(IntPtr window, uint message,
        IntPtr wParam, IntPtr lParam, uint flags, uint timeout, out IntPtr result);
    public static string[] GetFamilies() {
        var dc = GetDC(IntPtr.Zero);
        if (dc == IntPtr.Zero) throw new Win32Exception();
        try {
            var families = new SortedSet<string>(StringComparer.OrdinalIgnoreCase);
            var font = new LogFont { CharSet = 1, FaceName = "" };
            FontCallback callback = (entry, metric, type, data) => {
                var name = Marshal.PtrToStructure<LogFont>(entry).FaceName;
                if (!name.StartsWith("@", StringComparison.Ordinal)) families.Add(name);
                return 1;
            };
            EnumFontFamiliesEx(dc, ref font, callback, IntPtr.Zero, 0);
            return new List<string>(families).ToArray();
        } finally { ReleaseDC(IntPtr.Zero, dc); }
    }
}
'@
}

function Get-DotfilesFontFamily {
    [DotfilesFonts]::GetFamilies()
}

function Register-DotfilesUserFont {
    param(
        [Parameter(Mandatory)][string]$Path,
        [string]$RegistryPath = 'HKCU:\Software\Microsoft\Windows NT\CurrentVersion\Fonts',
        [switch]$Activate
    )
    if (-not (Test-Path -LiteralPath $Path -PathType Leaf)) { throw "Font file is missing: $Path" }
    $kind = switch ([IO.Path]::GetExtension($Path)) {
        '.ttf' { 'TrueType' }
        '.otf' { 'OpenType' }
        default { throw "Unsupported font file: $Path" }
    }
    $name = "$([IO.Path]::GetFileNameWithoutExtension($Path)) ($kind)"
    $registered = $null
    if (Test-Path -LiteralPath $RegistryPath) {
        $registered = (Get-Item -LiteralPath $RegistryPath).GetValue($name, $null)
    } else {
        New-Item -Path $RegistryPath -Force | Out-Null
    }
    $changed = $registered -cne $Path
    if ($changed) { Set-ItemProperty -LiteralPath $RegistryPath -Name $name -Value $Path }
    if ($changed -or $Activate) {
        if ([DotfilesFonts]::AddFontResource($Path) -eq 0) {
            throw "Windows could not activate font: $Path"
        }
        return $true
    }
    return $false
}

function Send-DotfilesFontChange {
    $result = [IntPtr]::Zero
    [void][DotfilesFonts]::SendMessageTimeout([IntPtr]0xffff, 0x001D,
        [IntPtr]::Zero, [IntPtr]::Zero, 2, 1000, [ref]$result)
}
