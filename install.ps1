#Requires -Version 7.3
# Dotfiles Install Script (Windows)
# Run after cloning: .\install.ps1

[Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSAvoidDefaultValueSwitchParameter', '',
    Justification = 'Install provisions missing tools by default; explicit $false opts out.')]
[CmdletBinding()]
param(
    [string]$GnuplotVersion,
    [switch]$AllowGnuplotElevation = $true,
    [Alias('AllowUvDownloads')]
    [switch]$AllowPyrightDownloads = $true,
    [string]$PyrightVersion,
    [switch]$AllowRuffDownloads = $true,
    [string]$RuffVersion,
    [switch]$RefreshTaskbar
)

$ErrorActionPreference = 'Stop'
$dotfilesDir = $PSScriptRoot
$scriptsDir = Join-Path $dotfilesDir "scripts"

Write-Host "Installing dotfiles from: $dotfilesDir" -ForegroundColor Cyan
Write-Host 'Missing tools may be downloaded; machine-wide installers may request elevation. Working tools are preserved.'

# 1. PowerShell profile isolation (move out of OneDrive)
Write-Host "`n--- PowerShell profile setup ---" -ForegroundColor Cyan
& (Join-Path $scriptsDir "setup-profile.ps1")

# 2. Development prerequisites
Write-Host "`n--- Development prerequisites ---" -ForegroundColor Cyan
& (Join-Path $scriptsDir "install-prerequisites.ps1") `
    -GnuplotVersion $GnuplotVersion -AllowGnuplotElevation:$AllowGnuplotElevation `
    -AllowPyrightDownloads:$AllowPyrightDownloads -PyrightVersion $PyrightVersion `
    -AllowRuffDownloads:$AllowRuffDownloads `
    -RuffVersion $RuffVersion

# 3. Nushell configuration (parallel; does not change the default shell)
Write-Host "`n--- Nushell configuration ---" -ForegroundColor Cyan
& (Join-Path $scriptsDir "install-nushell.ps1")

# 4. Doom Emacs (symlinks + deps + doom install)
Write-Host "`n--- Pi coding agent ---" -ForegroundColor Cyan
& (Join-Path $scriptsDir "install-pi.ps1")

# 5. Doom Emacs (symlinks + deps + doom install)
Write-Host "`n--- Doom Emacs ---" -ForegroundColor Cyan
& (Join-Path $scriptsDir "install-doom.ps1")

# 6. Compiled Hack worktree tooling
Write-Host "`n--- Hack worktree tooling ---" -ForegroundColor Cyan
& (Join-Path $scriptsDir "install-hack.ps1")

# 7. Cross-platform system operations CLI
Write-Host "`n--- System operations CLI ---" -ForegroundColor Cyan
if ($env:SYS_SKIP_SELF_INSTALL -eq "1") {
    Write-Host "sys is running this install; keeping the current executable." -ForegroundColor Gray
} else {
    & (Join-Path $scriptsDir "install-sys.ps1")
}

# 8. Shared editor navigation and coding-session skills
Write-Host "`n--- Shared editor and agent skills ---" -ForegroundColor Cyan
& (Join-Path $scriptsDir "install-skills.ps1")

# 9. Git performance settings (Windows-specific)
Write-Host "`n--- Git performance ---" -ForegroundColor Cyan
foreach ($key in @('core.preloadindex', 'core.fscache', 'core.untrackedCache', 'feature.manyFiles')) {
    $current = & git config --global --get $key
    if ($LASTEXITCODE -notin @(0, 1)) { throw "Could not inspect Git setting $key." }
    if ($current -cne 'true') {
        git config --global $key true
        if ($LASTEXITCODE -ne 0) { throw "Could not configure Git setting $key." }
    }
}
Write-Host "Git performance settings applied." -ForegroundColor Green

if ($RefreshTaskbar) {
    Write-Host "`n--- Doom taskbar cache ---" -ForegroundColor Cyan
    . (Join-Path $scriptsDir 'emacs-desktop.ps1')
    Repair-DotfilesEmacsTaskbar
}

Write-Host "`n--- Doom daemon and client ---" -ForegroundColor Cyan
& (Join-Path $scriptsDir 'restart-emacs-windows.ps1') -StartIfMissing

Write-Host "`nDotfiles installation complete!" -ForegroundColor Green
Write-Host "Run 'sys check' to verify everything is working." -ForegroundColor Gray
