#Requires -Version 7.3
param(
    [string]$ProgramsDirectory = [Environment]::GetFolderPath('Programs'),
    [string]$SendToDirectory = [Environment]::GetFolderPath('SendTo'),
    [string]$ClassesRoot = 'HKCU:\Software\Classes'
)

$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\emacs-windows.ps1"

if (-not $ProgramsDirectory -or -not $SendToDirectory -or $ClassesRoot -notlike 'HKCU:\*') {
    throw 'Current-user Start menu, Send to, and registry locations are required.'
}
$configuration = Get-DotfilesDoomClientConfiguration
$arguments = ConvertTo-DotfilesWindowsCommandLine $configuration.Arguments
$command = ConvertTo-DotfilesWindowsCommandLine (@($configuration.Target) + $configuration.Arguments)
$shell = New-Object -ComObject WScript.Shell
$script:emacsIntegrationChanged = $false
foreach ($directory in @($ProgramsDirectory, $SendToDirectory)) {
    New-Item -ItemType Directory -Path $directory -Force | Out-Null
    $shortcutPath = Join-Path $directory 'Doom Emacs.lnk'
    $shortcut = $shell.CreateShortcut($shortcutPath)
    if ((Test-Path -LiteralPath $shortcutPath) -and
        $shortcut.TargetPath -eq $configuration.Target -and $shortcut.Arguments -ceq $arguments -and
        $shortcut.WorkingDirectory -eq $env:USERPROFILE -and
        $shortcut.IconLocation -eq "$($configuration.Icon),0" -and
        $shortcut.Description -ceq 'Reuse Doom Emacs, starting a daemon if needed') { continue }
    $shortcut.TargetPath = $configuration.Target
    $shortcut.Arguments = $arguments
    $shortcut.WorkingDirectory = $env:USERPROFILE
    $shortcut.IconLocation = "$($configuration.Icon),0"
    $shortcut.Description = 'Reuse Doom Emacs, starting a daemon if needed'
    $shortcut.Save()
    $script:emacsIntegrationChanged = $true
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
if ($script:emacsIntegrationChanged) {
    [Dotfiles.EmacsShellNotifications]::SHChangeNotify(0x08000000, 0, [IntPtr]::Zero, [IntPtr]::Zero)
}
$mode = if ($configuration.NativeClient) { 'native client; PowerShell only for cold startup' } else {
    'managed PowerShell client; Windows short paths unavailable'
}
Write-Host "Doom Emacs Start menu, Send to, Open with, and folder actions ready ($mode)." -ForegroundColor Green
