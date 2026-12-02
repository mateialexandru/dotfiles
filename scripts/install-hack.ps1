# Build and install the compiled hack worktree manager.

$dotfilesDir = Split-Path -Parent $PSScriptRoot
$toolDir = Join-Path (Join-Path $dotfilesDir "tools") "hack"
. "$PSScriptRoot\install-state.ps1"
[void](Install-DotfilesRustTool -Name hack -ToolDirectory $toolDir)
$userHome = if ($env:HOME) { $env:HOME } else { $env:USERPROFILE }
if (-not (Test-Path -LiteralPath (Join-Path $userHome '.cache\hack\repos'))) {
    hack repos --refresh | Out-Null
    if ($LASTEXITCODE -ne 0) { throw 'Could not initialize the Hack repository index.' }
}

# v3 was dot-sourced into the PowerShell profile. Remove that now-dead source line.
$profileCandidates = @(
    (Join-Path $env:LOCALAPPDATA 'PowerShell\7\profile.ps1'),
    $PROFILE.CurrentUserCurrentHost
) | Select-Object -Unique

foreach ($profilePath in $profileCandidates) {
    if (-not (Test-Path $profilePath)) { continue }
    $lines = @(Get-Content $profilePath)
    $clean = @($lines | Where-Object { $_ -notmatch 'shell[\\/]hack\.ps1' })
    if ($clean.Count -ne $lines.Count) {
        Set-Content -Path $profilePath -Value $clean
        Write-Host "Removed the legacy hack.ps1 source from $profilePath" -ForegroundColor Gray
    }
}
