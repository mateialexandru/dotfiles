#Requires -Version 7.3
param(
    [Parameter(Mandatory)][long]$WindowId,
    [Parameter(Mandatory)][uint32]$ProcessId
)
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\emacs-desktop.ps1"
. "$PSScriptRoot\emacs-windows.ps1"
$configuration = Get-DotfilesDoomClientConfiguration
[void][Dotfiles.EmacsDesktop]::SetWindowIdentity([IntPtr]::new($WindowId), $ProcessId,
    $configuration.AppId, $configuration.RelaunchCommand, $configuration.IconResource)
