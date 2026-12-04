#Requires -Version 7.3
# doom.ps1 — Doom Emacs helpers (dot-source in your PowerShell profile)
#   . "<dotfiles>/config/shell/doom.ps1"

. "$PSScriptRoot/notify.ps1"

$script:DoomBin = Join-Path $PSScriptRoot '..\..\scripts\invoke-doom.ps1'
$script:DotfilesEmacsBin = Split-Path (Get-Command doom-launcher.exe -CommandType Application -ErrorAction Stop).Source
$env:PATH = $script:DotfilesEmacsBin + ';' + (($env:PATH -split ';' | Where-Object {
    $_.TrimEnd('\') -ine $script:DotfilesEmacsBin.TrimEnd('\')
}) -join ';')
$env:EDITOR = '"' + (Join-Path $script:DotfilesEmacsBin 'emacsclient.exe') + '" --create-frame'
$env:VISUAL = $env:EDITOR
$env:ALTERNATE_EDITOR = $null

function emacs {
    & (Join-Path $script:DotfilesEmacsBin 'emacs.exe') @args
}
function emacsclient { & (Join-Path $script:DotfilesEmacsBin 'emacsclient.exe') @args }
function emacsclientw { & (Join-Path $script:DotfilesEmacsBin 'emacsclientw.exe') @args }
function runemacs { & (Join-Path $script:DotfilesEmacsBin 'runemacs.exe') @args }

function dsync {
    <#
    .SYNOPSIS
    Run doom sync with visible progress output.
    #>
    if (-not (Test-Path $script:DoomBin)) {
        Write-Error "Doom CLI not found at $script:DoomBin"
        return
    }
    Write-Host "Running doom sync..." -ForegroundColor Cyan
    & $script:DoomBin -Command sync @args
    if ($LASTEXITCODE -eq 0) {
        Write-Host "doom sync complete." -ForegroundColor Green
        Send-Toast "Doom Sync" "Sync complete"
    } else {
        Write-Host "doom sync failed (exit $LASTEXITCODE)." -ForegroundColor Red
        Send-Toast "Doom Sync" "Sync FAILED (exit $LASTEXITCODE)"
    }
}
