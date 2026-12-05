#Requires -Version 7.3
param(
    [string]$Command = 'doctor',
    [string]$DoomDirectory = (Join-Path $env:USERPROFILE '.config\emacs'),
    [string]$EmacsExecutable,
    [switch]$Force
)

$ErrorActionPreference = 'Stop'
$doomArguments = @($args)
. "$PSScriptRoot\emacs-paths.ps1"
$PSNativeCommandArgumentPassing = 'Standard'
$names = @('EMACSDIR', '__DOOMSH', '__DOOMPID', '__DOOMSTEP', '__DOOMGEOM', '__DOOMPIPE', 'PATH',
    'EMACS_NATIVE_COMP_ROOT')
$saved = @{}
foreach ($name in $names) { $saved[$name] = [Environment]::GetEnvironmentVariable($name, 'Process') }
$dllDirectoryChanged = $false
try {
    $env:PATH = Get-DotfilesProcessPath
    $runtimeRoot = $env:EMACS_NATIVE_COMP_ROOT
    $selected = $null
    if (-not $EmacsExecutable) {
        $selected = Get-DotfilesEmacsRuntime
        $EmacsExecutable = $selected.Executable
        $runtimeRoot = $selected.CompilerRoot
        $env:EMACS_NATIVE_COMP_ROOT = if ($selected.NativeCompilation -ne $false) { $selected.CompilerRoot } else { $null }
    }
    $nativeRoot = $env:EMACS_NATIVE_COMP_ROOT
    if ($runtimeRoot) {
        $dllDirectory = Set-DotfilesEmacsDllDirectory -Directory (Join-Path $runtimeRoot 'bin')
        $dllDirectoryChanged = $true
        if ($selected) {
            $env:PATH = Get-DotfilesEmacsRuntimePath -CompilerRoot $runtimeRoot -Path $env:PATH
        } else {
            $env:PATH = "$(Join-Path $runtimeRoot 'bin');$env:PATH"
        }
    }
    $env:EMACSDIR = $DoomDirectory
    $env:__DOOMSH = 'ps1'
    $env:__DOOMPID = "$PID"
    $env:__DOOMSTEP = '0'
    $env:__DOOMGEOM = '120x40'
    # Doom drains stdin before command dispatch when an input pipe is advertised.
    $env:__DOOMPIPE = -join @(
        if ([Console]::IsInputRedirected) { '0' }
        if ([Console]::IsOutputRedirected) { '1' }
    )
    $options = @('--no-color')
    $suppressPrompts = $Force -or ($Command -eq 'upgrade' -and [Console]::IsInputRedirected)
    if ($suppressPrompts) { $options += '--force' }
    $bootstrap = "(setq warning-inhibit-types '((files missing-lexbind-cookie)) coding-system-for-write 'utf-8-unix)"
    $upgradePolicy = Join-Path $PSScriptRoot 'doom-upgrade.el' | ConvertTo-Json -Compress
    $bootstrap = "(progn $bootstrap (with-eval-after-load 'doom-straight (load $upgradePolicy nil t)))"
    if ($nativeRoot) {
        $bootstrap = "(progn $bootstrap (setq native-comp-async-jobs-number 2))"
    }
    function doom {
        $nativeArguments = @(
            '-q', '--no-site-file', '--batch', '--eval', $bootstrap,
            '--load', (Join-Path $DoomDirectory 'bin\doom'), '--') + $options + @($args)
        & $EmacsExecutable @nativeArguments
        $result = $LASTEXITCODE
        if ($result -eq 254) {
            # Doom hands initialized context to a generated shell continuation.
            $continuation = Join-Path $env:TEMP "doom.$($env:__DOOMPID).$($env:__DOOMSTEP).ps1"
            if (-not (Test-Path -LiteralPath $continuation -PathType Leaf)) {
                throw "Doom $Command requested a missing continuation: $continuation"
            }
            . $continuation
        } elseif ($result -ne 0) {
            throw "Doom $Command failed (exit $result)."
        }
    }
    if ($Command -eq 'upgrade') {
        # Prompt suppression must never discard uncommitted Doom source edits.
        $changes = @(& git -C $DoomDirectory status --porcelain)
        if ($LASTEXITCODE -ne 0) { throw 'Could not inspect Doom source changes.' }
        if ($changes.Count) { throw 'Doom contains local source changes; refusing to discard them during upgrade.' }
        if ($doomArguments.Count) {
            doom upgrade @doomArguments
        } else {
            $branch = & git -C $DoomDirectory symbolic-ref --quiet --short HEAD
            $branchResult = $LASTEXITCODE
            if ($branchResult -notin @(0, 1)) { throw 'Could not inspect the Doom branch.' }
            $coreRevision = & git -C $DoomDirectory rev-parse HEAD
            if ($LASTEXITCODE -ne 0) { throw 'Could not identify the installed Doom revision.' }
            if ($branchResult -eq 1) {
                Write-Host "Keeping detached Doom core at $coreRevision; updating packages..."
            } else {
                doom upgrade
            }
            $updatedRevision = & git -C $DoomDirectory rev-parse HEAD
            if ($LASTEXITCODE -ne 0) { throw 'Could not identify the upgraded Doom revision.' }
            if ($updatedRevision -ceq $coreRevision) {
                # An unchanged core makes 'doom upgrade' exit before checking packages.
                doom upgrade -p
            }
        }
    } else {
        doom $Command @doomArguments
    }
} finally {
    foreach ($name in $names) { Set-Item -LiteralPath "Env:$name" -Value $saved[$name] }
    if ($dllDirectoryChanged) { [void](Set-DotfilesEmacsDllDirectory -Directory $dllDirectory) }
}
