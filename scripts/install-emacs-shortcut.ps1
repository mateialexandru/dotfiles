#Requires -Version 7.3
param(
    [string]$ProgramsDirectory = [Environment]::GetFolderPath('Programs'),
    [string]$SendToDirectory = [Environment]::GetFolderPath('SendTo'),
    [string]$TaskbarDirectory = (Join-Path $env:APPDATA 'Microsoft\Internet Explorer\Quick Launch\User Pinned\TaskBar'),
    [string]$DesktopDirectory = [Environment]::GetFolderPath('DesktopDirectory'),
    [string]$ClassesRoot = 'HKCU:\Software\Classes',
    [string]$AppPathsRoot = 'HKCU:\Software\Microsoft\Windows\CurrentVersion\App Paths',
    [string]$EnvironmentRoot = 'HKCU:\Environment',
    [string]$DesktopLauncher
)

$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\emacs-windows.ps1"
. "$PSScriptRoot\emacs-desktop.ps1"

$liveTaskbar = Join-Path $env:APPDATA 'Microsoft\Internet Explorer\Quick Launch\User Pinned\TaskBar'
$pinBaseline = if ($TaskbarDirectory -and
    [IO.Path]::GetFullPath($TaskbarDirectory).TrimEnd('\') -ieq [IO.Path]::GetFullPath($liveTaskbar).TrimEnd('\')) {
    Get-DotfilesTaskbarPinSnapshot
}

if (-not $ProgramsDirectory -or -not $SendToDirectory -or $ClassesRoot -notlike 'HKCU:\*' -or
    $AppPathsRoot -notlike 'HKCU:\*' -or $EnvironmentRoot -notlike 'HKCU:\*') {
    throw 'Current-user Start menu, Send to, and registry locations are required.'
}
if (-not $DesktopLauncher) {
    . "$PSScriptRoot\install-state.ps1"
    [void](Install-DotfilesRustTool -Name doom-launcher -ToolDirectory (Join-Path $PSScriptRoot '..\tools\doom-launcher') `
        -BinaryNames @('doom-launcher', 'emacs', 'runemacs', 'emacsclient', 'emacsclientw'))
    $DesktopLauncher = (Get-Command doom-launcher.exe -CommandType Application -ErrorAction Stop).Source
}
Set-DotfilesEmacsActivation -DesktopLauncher $DesktopLauncher
$configuration = Get-DotfilesDoomClientConfiguration -DesktopLauncher $DesktopLauncher
$arguments = ConvertTo-DotfilesWindowsCommandLine $configuration.Arguments
$command = ConvertTo-DotfilesWindowsCommandLine (@($configuration.Target) + $configuration.Arguments)
$shell = New-Object -ComObject WScript.Shell
$script:emacsIntegrationChanged = $false
$script:emacsAssociationsChanged = $false
$script:emacsEnvironmentChanged = $false
$shortcutPaths = @()
$shortcutOverrides = @{}
$retiredShortcuts = @()
$canonicalShortcut = Join-Path $ProgramsDirectory 'Doom Emacs.lnk'
foreach ($directory in @($ProgramsDirectory, $SendToDirectory)) {
    New-Item -ItemType Directory -Path $directory -Force | Out-Null
    $shortcutPaths += Join-Path $directory 'Doom Emacs.lnk'
}
foreach ($directory in @($ProgramsDirectory, $SendToDirectory, $TaskbarDirectory, $DesktopDirectory)) {
    if (-not $directory -or -not (Test-Path -LiteralPath $directory -PathType Container)) { continue }
    foreach ($item in Get-ChildItem -LiteralPath $directory -Filter '*.lnk' -File -Recurse) {
        $link = $shell.CreateShortcut($item.FullName)
        try {
            $oldTarget = [string]$link.TargetPath
            $knownTarget = [IO.Path]::GetFileName($oldTarget) -in
                @('emacs.exe', 'runemacs.exe', 'emacsclient.exe', 'emacsclientw.exe')
            $oldArguments = [string]$link.Arguments
        } finally { [void][Runtime.InteropServices.Marshal]::FinalReleaseComObject($link) }
        $managed = [Dotfiles.EmacsDesktop]::GetShortcutAppId($item.FullName) -ceq $configuration.AppId
        if (-not ($knownTarget -or $managed -or $item.Name -eq 'Doom Emacs.lnk')) { continue }
        $parsed = @([Dotfiles.EmacsDesktop]::ParseArguments($oldArguments))
        if ($managed) {
            $parsed = if ($oldTarget -eq $configuration.DesktopLauncher -or
                [IO.Path]::GetFileName($oldTarget) -eq 'doom-launcher.exe') {
                if ($parsed.Count -ge 2 -and [IO.Path]::GetFileName($parsed[0]) -eq 'pwsh.exe' -and
                    [IO.Path]::GetFileName($parsed[1]) -eq 'emacs-windows.ps1') { @($parsed | Select-Object -Skip 2) }
                else { @($parsed) }
            } else { @() }
            if ($item.FullName -eq $canonicalShortcut) { $parsed = @() }
        }
        if (Test-DotfilesEmacsNoInitArguments -Arguments $parsed) { continue }
        if ($directory -eq $ProgramsDirectory -and $item.FullName -ne $canonicalShortcut -and
            (($managed -and -not $parsed.Count) -or
                $item.Name -match '^(?:GNU |Doom )?Emacs(?:\s*Client)?(?: \(\d+\))?\.lnk$')) {
            $retiredShortcuts += $item.FullName
            continue
        }
        $shortcutPaths += $item.FullName
        if ($parsed.Count) {
            $shortcutOverrides[$item.FullName] = @{
                Target = $configuration.DesktopLauncher
                Arguments = ConvertTo-DotfilesWindowsCommandLine ($configuration.DesktopArguments + $parsed)
            }
        }
    }
}
foreach ($shortcutPath in @($shortcutPaths | Select-Object -Unique)) {
    $target = $configuration.Target
    $shortcutArguments = $arguments
    if ($shortcutOverrides.ContainsKey($shortcutPath)) {
        $target = $shortcutOverrides[$shortcutPath].Target
        $shortcutArguments = $shortcutOverrides[$shortcutPath].Arguments
    }
    $exists = Test-Path -LiteralPath $shortcutPath -PathType Leaf
    $shortcut = $shell.CreateShortcut($shortcutPath)
    try {
        $changed = -not ($exists -and
            $shortcut.TargetPath -eq $target -and $shortcut.Arguments -ceq $shortcutArguments -and
            $shortcut.WorkingDirectory -eq $env:USERPROFILE -and
            $shortcut.IconLocation -eq $configuration.IconResource -and
            $shortcut.Description -ceq 'Reuse Doom Emacs, starting a daemon if needed')
    } finally { [void][Runtime.InteropServices.Marshal]::FinalReleaseComObject($shortcut) }
    if (-not $changed) {
        $identity = [Dotfiles.EmacsDesktop]::GetShortcutIdentity($shortcutPath)
        $changed = $identity[0] -cne $configuration.AppId -or $identity[1] -cne $configuration.RelaunchCommand -or
            $identity[2] -cne $configuration.IconResource -or $identity[3] -cne 'Doom Emacs'
    }
    if ($changed) {
        $staging = Join-Path (Split-Path $shortcutPath) ".dotfiles-$([guid]::NewGuid().ToString('N')).lnk"
        try {
            $shortcut = $shell.CreateShortcut($staging)
            try {
                $shortcut.TargetPath = $target
                $shortcut.Arguments = $shortcutArguments
                $shortcut.WorkingDirectory = $env:USERPROFILE
                $shortcut.IconLocation = $configuration.IconResource
                $shortcut.Description = 'Reuse Doom Emacs, starting a daemon if needed'
                $shortcut.Save()
            } finally { [void][Runtime.InteropServices.Marshal]::FinalReleaseComObject($shortcut) }
            [void][Dotfiles.EmacsDesktop]::SetShortcutIdentity($staging, $configuration.AppId,
                $configuration.RelaunchCommand, $configuration.IconResource)
            # Shell safe-save renames the original to ~RF*.TMP; persistent pins follow that file identity.
            # Prepare everything on an unpinned sibling, then preserve the existing file record in place.
            [IO.File]::WriteAllBytes($shortcutPath, [IO.File]::ReadAllBytes($staging))
        } finally {
            for ($attempt = 0; $attempt -lt 20; $attempt++) {
                try { [IO.File]::Delete($staging); break }
                catch [IO.IOException] {
                    if ($attempt -eq 19) { throw }
                    Start-Sleep -Milliseconds 100
                }
            }
        }
        [Dotfiles.EmacsDesktop]::NotifyShortcutChanged($shortcutPath)
        $script:emacsIntegrationChanged = $true
    }
}

$runtime = Get-DotfilesEmacsRuntime
foreach ($process in [Diagnostics.Process]::GetProcessesByName('emacs')) {
    try {
        if ($process.SessionId -ne [Diagnostics.Process]::GetCurrentProcess().SessionId -or
            $process.MainModule.FileName -ne $runtime.Executable) { continue }
        foreach ($window in [Dotfiles.EmacsDesktop]::GetEmacsWindows($process.Id)) {
            if ([Dotfiles.EmacsDesktop]::SetWindowIdentity($window, $process.Id, $configuration.AppId,
                    $configuration.RelaunchCommand, $configuration.IconResource)) {
                $script:emacsIntegrationChanged = $true
            }
        }
    } finally { $process.Dispose() }
}

function Set-EmacsRegistryValue {
    [CmdletBinding(SupportsShouldProcess)]
    param([string]$Path, [string]$Name, [string]$Value)
    if (Test-Path -LiteralPath $Path) {
        $key = Get-Item -LiteralPath $Path -ErrorAction Stop
        $valueName = if ($Name -eq '(Default)') { '' } else { $Name }
        if ($key.GetValue($valueName, $null, [Microsoft.Win32.RegistryValueOptions]::DoNotExpandEnvironmentNames) -ceq $Value) {
            return
        }
    }
    if (-not $PSCmdlet.ShouldProcess($Path, "Set registry value '$Name'")) { return }
    if (-not (Test-Path -LiteralPath $Path)) { New-Item -Path $Path -Force | Out-Null }
    Set-ItemProperty -LiteralPath $Path -Name $Name -Value $Value
    $script:emacsIntegrationChanged = $true
    if ($Path -ceq $EnvironmentRoot) { $script:emacsEnvironmentChanged = $true }
    else { $script:emacsAssociationsChanged = $true }
}

$icon = "$($configuration.Icon),0"
$fileCommand = "$command `"%1`""
Set-EmacsRegistryValue "$ClassesRoot\*\shell\OpenWithEmacs" '(Default)' 'Open with Doom Emacs'
Set-EmacsRegistryValue "$ClassesRoot\*\shell\OpenWithEmacs" 'Icon' $icon
Set-EmacsRegistryValue "$ClassesRoot\*\shell\OpenWithEmacs\command" '(Default)' $fileCommand
foreach ($entry in @(
    @{ Key = 'Directory\shell\OpenInEmacs'; Placeholder = '%1' },
    @{ Key = 'Directory\Background\shell\OpenInEmacs'; Placeholder = '%V' }
)) {
    $key = "$ClassesRoot\$($entry.Key)"
    Set-EmacsRegistryValue $key '(Default)' 'Open in Doom Emacs'
    Set-EmacsRegistryValue $key 'Icon' $icon
    # A final dot keeps drive roots from escaping the command-line closing quote.
    Set-EmacsRegistryValue "$key\command" '(Default)' "$command `"$($entry.Placeholder)\.`""
}

$progId = 'Dotfiles.DoomEmacs'
Set-EmacsRegistryValue "$ClassesRoot\$progId" '(Default)' 'Doom Emacs document'
Set-EmacsRegistryValue "$ClassesRoot\$progId\Application" 'ApplicationName' 'Doom Emacs'
Set-EmacsRegistryValue "$ClassesRoot\$progId\DefaultIcon" '(Default)' $icon
Set-EmacsRegistryValue "$ClassesRoot\$progId\shell\open\command" '(Default)' $fileCommand
$nativeBin = Split-Path $configuration.DesktopLauncher
foreach ($name in @('emacs.exe', 'runemacs.exe', 'emacsclient.exe', 'emacsclientw.exe')) {
    Set-EmacsRegistryValue "$AppPathsRoot\$name" '(Default)' (Join-Path $nativeBin $name)
    Set-EmacsRegistryValue "$ClassesRoot\Applications\$name" 'FriendlyAppName' 'Doom Emacs'
    Set-EmacsRegistryValue "$ClassesRoot\Applications\$name\DefaultIcon" '(Default)' $icon
    Set-EmacsRegistryValue "$ClassesRoot\Applications\$name\shell\open\command" '(Default)' $fileCommand
}
$editor = ConvertTo-DotfilesWindowsCommandLine @((Join-Path $nativeBin 'emacsclient.exe'), '--create-frame')
foreach ($name in @('EDITOR', 'VISUAL')) { Set-EmacsRegistryValue $EnvironmentRoot $name $editor }
foreach ($extension in @('.txt', '.md', '.org', '.el', '.ps1', '.psm1', '.psd1', '.json', '.jsonc',
    '.yaml', '.yml', '.toml', '.xml', '.html', '.css', '.js', '.jsx', '.ts', '.tsx', '.py',
    '.rs', '.c', '.h', '.cpp', '.hpp', '.cs', '.sh', '.nu', '.tex', '.sql')) {
    Set-EmacsRegistryValue "$ClassesRoot\$extension\OpenWithProgids" $progId ''
    Set-EmacsRegistryValue "$ClassesRoot\Applications\emacsclientw.exe\SupportedTypes" $extension ''
}
if (-not ('Dotfiles.EmacsShellNotifications' -as [type])) {
    Add-Type -TypeDefinition @'
using System;
using System.Runtime.InteropServices;
namespace Dotfiles {
    public static class EmacsShellNotifications {
        [DllImport("shell32.dll")]
        public static extern void SHChangeNotify(uint change, uint flags, IntPtr first, IntPtr second);
        [DllImport("user32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
        private static extern IntPtr SendMessageTimeout(IntPtr window, uint message, IntPtr first,
            string second, uint flags, uint timeout, out UIntPtr result);
        public static bool EnvironmentChanged() {
            UIntPtr result;
            return SendMessageTimeout(new IntPtr(0xffff), 0x001a, IntPtr.Zero, "Environment", 2, 1000, out result) != IntPtr.Zero;
        }
    }
}
'@
}
foreach ($path in $retiredShortcuts) {
    Remove-Item -LiteralPath $path -Force -ErrorAction Stop
    [Dotfiles.EmacsDesktop]::NotifyShortcutDeleted($path)
    $script:emacsIntegrationChanged = $true
    Write-Host "Retired duplicate Emacs Start menu entry: $path" -ForegroundColor Gray
}
if ($script:emacsAssociationsChanged) {
    [Dotfiles.EmacsShellNotifications]::SHChangeNotify(0x08000000, 0, [IntPtr]::Zero, [IntPtr]::Zero)
}
if ($script:emacsEnvironmentChanged -and -not [Dotfiles.EmacsShellNotifications]::EnvironmentChanged()) {
    Write-Warning 'Editor environment is saved, but some applications did not acknowledge the update; open a new session to pick it up.'
}
if ($pinBaseline) {
    Assert-DotfilesTaskbarPinsPreserved -Before $pinBaseline -After (Get-DotfilesTaskbarPinSnapshot)
}
$mode = 'stable native activation; console-free cold startup'
Write-Host "Doom Emacs Start menu, Send to, Open with, and folder actions ready ($mode)." -ForegroundColor Green
