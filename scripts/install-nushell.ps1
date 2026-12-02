# Add the public and optional private Nu configuration through user autoload.
# Deliberately does not edit config.nu, PowerShell profiles, or terminal defaults.

$dotfilesDir = Split-Path -Parent $PSScriptRoot
. "$PSScriptRoot\install-state.ps1"
$nu = Get-Command nu -ErrorAction SilentlyContinue
if (-not $nu) {
    Write-Error "nu is not installed"
    exit 1
}

$autoloadDir = (& $nu.Source -n -c '$nu.user-autoload-dirs | first').Trim()
New-Item -ItemType Directory -Force -Path $autoloadDir | Out-Null

function Set-ConfigLink($source, $target) {
    if (-not (Test-Path -LiteralPath $source -PathType Leaf)) { throw "Nushell source is missing: $source" }
    $item = Get-Item -LiteralPath $target -Force -ErrorAction SilentlyContinue
    if ($item) {
        if ($item.LinkType -eq "SymbolicLink") {
            if ([string]$item.Target -eq $source) { return }
            Remove-Item $target -Force
            New-Item -ItemType SymbolicLink -Path $target -Target $source | Out-Null
            Write-Host "Relinked $target -> $source" -ForegroundColor Gray
        } else {
            Write-Warning "$target exists and is not a symlink; leaving it alone."
        }
    } else {
        New-Item -ItemType SymbolicLink -Path $target -Target $source | Out-Null
        Write-Host "Linked $target -> $source" -ForegroundColor Green
    }
}

$publicConfig = Join-Path $dotfilesDir "config\nushell\dotfiles.nu"
$publicTarget = Join-Path $autoloadDir "10-dotfiles.nu"
Set-ConfigLink $publicConfig $publicTarget

if (Get-Command zoxide -ErrorAction SilentlyContinue) {
    $content = @(& zoxide init nushell)
    if ($LASTEXITCODE -ne 0) { throw 'Could not generate Nushell zoxide integration.' }
    [void](Set-DotfilesInstallContent -Path (Join-Path $autoloadDir '20-dotfiles-zoxide.nu') `
        -Content (($content -join "`n") + "`n"))
}

if (Get-Command fzf -ErrorAction SilentlyContinue) {
    $content = @(& fzf --nushell)
    if ($LASTEXITCODE -ne 0) { throw 'Could not generate Nushell fzf integration.' }
    [void](Set-DotfilesInstallContent -Path (Join-Path $autoloadDir '30-dotfiles-fzf.nu') `
        -Content (($content -join "`n") + "`n"))
}

$layersDir = Join-Path $env:USERPROFILE ".config\dotfiles\layers.d"
$desiredLayers = @{}
if (Test-Path $layersDir) {
    foreach ($layer in Get-ChildItem -Path $layersDir -Directory) {
        $privateConfig = Join-Path $layer.FullName "shell\init.nu"
        if (Test-Path $privateConfig) {
            $target = Join-Path $autoloadDir "50-layer-$($layer.Name).nu"
            $desiredLayers[$target] = $privateConfig
            Set-ConfigLink $privateConfig $target
        }
    }
}
Get-ChildItem -Path $autoloadDir -Filter '50-layer-*.nu' -Force |
    Where-Object { $_.LinkType -eq 'SymbolicLink' -and -not $desiredLayers.ContainsKey($_.FullName) } |
    Remove-Item -Force

Write-Host "Nushell config ready. Run 'nu' to try it; your default shell is unchanged." -ForegroundColor Green
