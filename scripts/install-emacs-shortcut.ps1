#Requires -Version 7.3
param(
    [string]$ProgramsDirectory = [Environment]::GetFolderPath('Programs'),
    [string]$SendToDirectory = [Environment]::GetFolderPath('SendTo'),
    [string]$TaskbarDirectory = (Join-Path $env:APPDATA 'Microsoft\Internet Explorer\Quick Launch\User Pinned\TaskBar'),
    [string]$DesktopDirectory = [Environment]::GetFolderPath('DesktopDirectory'),
    [string]$ClassesRoot = 'HKCU:\Software\Classes',
    [string]$DesktopLauncher
)

$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\emacs-windows.ps1"
. "$PSScriptRoot\emacs-desktop.ps1"

if (-not $ProgramsDirectory -or -not $SendToDirectory -or $ClassesRoot -notlike 'HKCU:\*') {
    throw 'Current-user Start menu, Send to, and registry locations are required.'
}
if (-not $DesktopLauncher) {
    . "$PSScriptRoot\install-state.ps1"
    [void](Install-DotfilesRustTool -Name doom-launcher -ToolDirectory (Join-Path $PSScriptRoot '..\tools\doom-launcher'))
}
$configuration = Get-DotfilesDoomClientConfiguration -DesktopLauncher $DesktopLauncher
$arguments = ConvertTo-DotfilesWindowsCommandLine $configuration.Arguments
$command = ConvertTo-DotfilesWindowsCommandLine (@($configuration.Target) + $configuration.Arguments)
$shell = New-Object -ComObject WScript.Shell
$script:emacsIntegrationChanged = $false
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
                @($parsed | Select-Object -Skip 2)
            } else { @() }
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
    $shortcut = $shell.CreateShortcut($shortcutPath)
    $changed = $false
    if (-not ((Test-Path -LiteralPath $shortcutPath) -and
        $shortcut.TargetPath -eq $target -and $shortcut.Arguments -ceq $shortcutArguments -and
        $shortcut.WorkingDirectory -eq $env:USERPROFILE -and
        $shortcut.IconLocation -eq $configuration.IconResource -and
        $shortcut.Description -ceq 'Reuse Doom Emacs, starting a daemon if needed')) {
        $shortcut.TargetPath = $target
        $shortcut.Arguments = $shortcutArguments
        $shortcut.WorkingDirectory = $env:USERPROFILE
        $shortcut.IconLocation = $configuration.IconResource
        $shortcut.Description = 'Reuse Doom Emacs, starting a daemon if needed'
        $shortcut.Save()
        $changed = $true
    }
    if ([Dotfiles.EmacsDesktop]::SetShortcutIdentity($shortcutPath, $configuration.AppId,
            $configuration.RelaunchCommand, $configuration.IconResource)) { $changed = $true }
    if ($changed) {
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
Set-EmacsRegistryValue "$ClassesRoot\Applications\emacsclientw.exe" 'FriendlyAppName' 'Doom Emacs'
Set-EmacsRegistryValue "$ClassesRoot\Applications\emacsclientw.exe\DefaultIcon" '(Default)' $icon
Set-EmacsRegistryValue "$ClassesRoot\Applications\emacsclientw.exe\shell\open\command" '(Default)' $fileCommand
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
if ($script:emacsIntegrationChanged) {
    [Dotfiles.EmacsShellNotifications]::SHChangeNotify(0x08000000, 0, [IntPtr]::Zero, [IntPtr]::Zero)
}
$mode = if ($configuration.NativeClient) { 'native client; console-free cold startup' } else {
    'console-free managed client; Windows short paths unavailable'
}
Write-Host "Doom Emacs Start menu, Send to, Open with, and folder actions ready ($mode)." -ForegroundColor Green
