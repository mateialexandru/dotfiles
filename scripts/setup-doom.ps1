#Requires -Version 7.3
# Doom Emacs Windows Setup Script
# Installs required dependencies via winget (idempotent)

param(
    [switch]$AddDefenderExclusions  # Add Windows Defender exclusions (requires admin)
)

$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\emacs-paths.ps1"
$installStateHelper = Join-Path $PSScriptRoot 'install-state.ps1'
. $installStateHelper

# Windows Defender Exclusions for Emacs Performance
# Emacs compiles many .elc files which triggers constant AV scanning
function Add-EmacsDefenderExclusions {
    $env:PATH = [Environment]::GetEnvironmentVariable('PATH', 'Machine') + ';' +
        [Environment]::GetEnvironmentVariable('PATH', 'User')
    $paths = @(Get-DotfilesEmacsPaths | Select-Object -Unique)
    if (-not $paths.Count) { throw 'No active Emacs paths found; no exclusions added.' }

    Write-Host "`nConfiguring Windows Defender exclusions..." -ForegroundColor Cyan

    # Check if running as admin
    $isAdmin = ([Security.Principal.WindowsPrincipal][Security.Principal.WindowsIdentity]::GetCurrent()).IsInRole([Security.Principal.WindowsBuiltInRole]::Administrator)
    if (-not $isAdmin) {
        throw 'Adding approved Defender exclusions requires Administrator privileges.'
    }

    foreach ($path in $paths) {
        if (Test-Path $path) {
            try {
                $existing = @((Get-MpPreference -ErrorAction Stop).ExclusionPath)
                if ($path -notin $existing) {
                    Add-MpPreference -ExclusionPath $path -ErrorAction Stop
                }
                $confirmed = @((Get-MpPreference -ErrorAction Stop).ExclusionPath)
                if ($path -notin $confirmed) { throw "Defender did not retain exclusion: $path" }
                Write-Host "  Verified exclusion: $path" -ForegroundColor Green
            } catch {
                throw "Could not configure exclusion for $path. Stop and consult IT; do not bypass policy. $($_.Exception.Message)"
            }
        } else {
            Write-Host "  Skipped (not found): $path" -ForegroundColor DarkGray
        }
    }

    Write-Host 'Approved exclusions verified. Network protection is unchanged.' -ForegroundColor Green
}

# If -AddDefenderExclusions flag is set, just do that and exit
if ($AddDefenderExclusions) {
    Add-EmacsDefenderExclusions
    exit 0
}

# Set HOME environment variable (required for Emacs to find .emacs.d/.config/emacs)
$homePath = $env:USERPROFILE
if ([System.Environment]::GetEnvironmentVariable("HOME", "User") -ne $homePath) {
    [System.Environment]::SetEnvironmentVariable("HOME", $homePath, "User")
    Write-Host "HOME environment variable set to: $homePath"
} else {
    Write-Host "HOME environment variable already set."
}

# Dependencies are installed by install-prerequisites.ps1 (run first via install.ps1)

Write-Host "`nChecking and synchronizing Doom Emacs..."
$doomSetupInvoker = Join-Path $PSScriptRoot 'invoke-doom.ps1'
$emacsShortcutInstaller = Join-Path $PSScriptRoot 'install-emacs-shortcut.ps1'

$env:HOME = $env:USERPROFILE
$env:PATH = [Environment]::GetEnvironmentVariable('PATH', 'Machine') + ';' +
    [Environment]::GetEnvironmentVariable('PATH', 'User')
$doomDir = Join-Path $env:HOME '.config\emacs'
$doomBin = Join-Path $doomDir 'bin'

# Clone only if not already present
if (-not (Test-Path $doomDir)) {
    Write-Host 'Cloning Doom Emacs...' -ForegroundColor Cyan
    git clone --depth 1 https://github.com/doomemacs/doomemacs $doomDir
    if ($LASTEXITCODE -ne 0) { throw 'Doom clone failed.' }
} else {
    Write-Host 'Doom Emacs already cloned.' -ForegroundColor Green
}

# Add to PATH if not already present
$currentPath = [System.Environment]::GetEnvironmentVariable('PATH', 'User')
if ($currentPath -notlike "*$doomBin*") {
    Write-Host 'Adding Doom to PATH...' -ForegroundColor Cyan
    [System.Environment]::SetEnvironmentVariable('PATH', "$currentPath;$doomBin", 'User')
    $env:PATH = "$env:PATH;$doomBin"
} else {
    Write-Host 'Doom already in PATH.' -ForegroundColor Green
}

$selectedEmacs = Get-DotfilesEmacsRuntime
$emacsExe = $selectedEmacs.Executable
if ($emacsExe) {
    $emacsBin = Split-Path $emacsExe
    if ($env:PATH -notlike "*$emacsBin*") {
        Write-Host "Adding Emacs to PATH: $emacsBin" -ForegroundColor Cyan
        $env:PATH = "$emacsBin;$env:PATH"
    }
} else {
    throw 'emacs.exe not found; cannot synchronize Doom.'
}

function Invoke-DoomSetupCommand([string]$Command, [string[]]$Arguments = @()) {
    & $doomSetupInvoker -Command $Command -DoomDirectory $doomDir -EmacsExecutable '' -Force @Arguments
}

# Installation reconciles local inputs; upstream upgrades are explicit.
$doomLocal = Join-Path $env:HOME '.config\emacs\.local'
if (-not (Test-Path $doomLocal)) {
    Write-Host 'Running doom install...' -ForegroundColor Cyan
    Invoke-DoomSetupCommand 'install'
}
$syncInputs = @('init.el', 'packages.el', 'cli.el') | ForEach-Object {
    Join-Path (Join-Path $env:HOME '.config\doom') $_
}
$autoloadDirectory = Join-Path $env:HOME '.config\doom\autoload'
if (Test-Path -LiteralPath $autoloadDirectory) {
    $syncInputs += Get-ChildItem -LiteralPath $autoloadDirectory -Recurse -File | Select-Object -ExpandProperty FullName
}
$syncInputs += $doomSetupInvoker
$syncInputs += $installStateHelper
$layers = Join-Path $env:HOME '.config\dotfiles\layers.d'
if (Test-Path -LiteralPath $layers) {
    $syncInputs += Get-ChildItem -LiteralPath $layers -Directory | ForEach-Object {
        foreach ($name in @('init.el', 'packages.el')) {
            Join-Path $_.FullName "doom\$name"
        }
    }
}
$coreRevision = & git -C $doomDir rev-parse HEAD
if ($LASTEXITCODE -ne 0) { throw 'Could not identify the installed Doom revision.' }
[void](Invoke-DotfilesTrackedInstall -Name doom-sync -InputFiles $syncInputs `
    -InputValues @($coreRevision, $emacsExe) -OutputPaths {
        $profileEtc = Join-Path $doomLocal 'etc\@'
        Join-Path $profileEtc 'init.d\05-doom.init.el'
        foreach ($directory in @($profileEtc, (Join-Path $profileEtc 'init.d'))) {
            if (Test-Path -LiteralPath $directory) {
                Get-ChildItem -LiteralPath $directory -File -Filter '*.el' | Select-Object -ExpandProperty FullName
            }
        }
        $straight = Join-Path $doomLocal 'straight'
        $repositories = Join-Path $straight 'repos'
        $repositories
        if (Test-Path -LiteralPath $repositories) {
            Get-ChildItem -LiteralPath $repositories -Directory | ForEach-Object {
                $head = Join-Path $_.FullName '.git\HEAD'
                if (Test-Path -LiteralPath $head -PathType Leaf) { $head }
            }
        }
        if (Test-Path -LiteralPath $straight) {
            Get-ChildItem -LiteralPath $straight -Directory -Filter 'build-*' | Select-Object -ExpandProperty FullName
            Get-ChildItem -LiteralPath $straight -File -Filter 'build-*-cache.el' | Select-Object -ExpandProperty FullName
        }
    } -Action { Invoke-DoomSetupCommand 'sync' })

# Doom's PlantUML module checks its profile data directory, while the shared
# prerequisite installer keeps the downloaded jar under LOCALAPPDATA.
$plantumlSource = Join-Path $env:LOCALAPPDATA 'plantuml\plantuml.jar'
$plantumlTarget = Join-Path $doomLocal 'etc\plantuml.jar'
if (Test-Path $plantumlSource) {
    New-Item -ItemType Directory -Path (Split-Path $plantumlTarget) -Force | Out-Null
    if (-not (Test-Path -LiteralPath $plantumlTarget) -or
        (Get-FileHash -LiteralPath $plantumlSource).Hash -ne (Get-FileHash -LiteralPath $plantumlTarget).Hash) {
        Copy-Item $plantumlSource $plantumlTarget -Force
        Write-Host "Installed Doom PlantUML jar: $plantumlTarget" -ForegroundColor Green
    }
}

# Install CSharpier (C# formatter for apheleia)
$csharpierInstalled = dotnet tool list --global 2>$null | Select-String 'csharpier'
if ($LASTEXITCODE -ne 0) { throw 'Could not inspect global .NET tools.' }
if ($csharpierInstalled) {
    Write-Host 'CSharpier already installed.' -ForegroundColor Green
} else {
    Write-Host 'Installing CSharpier...' -ForegroundColor Cyan
    dotnet tool install --global csharpier
    if ($LASTEXITCODE -ne 0) { throw 'CSharpier installation failed.' }
}

# Platform settings live in the repository's config-windows.el. Never append
# machine setup to the symlinked public config, which would dirty the checkout.

& $emacsShortcutInstaller
Write-Host "`nDoom setup complete." -ForegroundColor Cyan
