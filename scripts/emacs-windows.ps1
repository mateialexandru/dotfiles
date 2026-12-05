#Requires -Version 7.3
param(
    [switch]$Client,
    [switch]$Gui,
    [switch]$DoomClient,
    [switch]$EnsureDoom,
    [string[]]$EmacsArguments = @()
)

function Get-DotfilesEmacsRuntime {
    $receipt = Join-Path $PSScriptRoot '..\.build\emacs\accepted.json'
    if (-not (Test-Path -LiteralPath $receipt)) {
        throw 'No accepted Emacs build. Run scripts\build-emacs-windows.ps1.'
    }
    $build = Get-Content -LiteralPath $receipt -Raw -ErrorAction Stop | ConvertFrom-Json
    if (-not $build.executable -or -not (Test-Path -LiteralPath $build.executable) -or
        -not $build.compilerRoot -or -not (Test-Path -LiteralPath "$($build.compilerRoot)\bin") -or
        ($build.nativeCompilation -ne $false -and -not (Test-Path -LiteralPath "$($build.compilerRoot)\bin\libgccjit-0.dll"))) {
        throw 'Accepted Emacs installation is incomplete. Run scripts\build-emacs-windows.ps1.'
    }
    $bin = Split-Path $build.executable
    [pscustomobject]@{
        Executable = $build.executable
        GuiExecutable = Join-Path $bin 'runemacs.exe'
        Client = Join-Path $bin 'emacsclient.exe'
        GuiClient = Join-Path $bin 'emacsclientw.exe'
        CompilerRoot = $build.compilerRoot
        NativeCompilation = $build.nativeCompilation -ne $false
    }
}

function Invoke-DotfilesEmacs {
    param([switch]$Client, [switch]$Gui, [string[]]$Arguments = @())
    $runtime = Get-DotfilesEmacsRuntime
    $executable = if ($Client) {
        if ($Gui) { $runtime.GuiClient } else { $runtime.Client }
    } elseif ($Gui) { $runtime.GuiExecutable } else { $runtime.Executable }
    if (-not (Test-Path -LiteralPath $executable)) { throw "Emacs executable is missing: $executable" }
    $path = $env:PATH
    $compiler = $env:EMACS_NATIVE_COMP_ROOT
    $serverFile = $env:EMACS_SERVER_FILE
    $alternateEditor = $env:ALTERNATE_EDITOR
    $daemon = -not $Client -and [bool]($Arguments -match '^--daemon(?:=[A-Za-z0-9._-]+)?$')
    $dllDirectory = Set-DotfilesEmacsDllDirectory -Directory (Join-Path $runtime.CompilerRoot 'bin')
    try {
        $PSNativeCommandArgumentPassing = 'Standard'
        $env:EMACS_NATIVE_COMP_ROOT = if ($runtime.NativeCompilation -ne $false) { $runtime.CompilerRoot } else { $null }
        $env:PATH = Get-DotfilesEmacsRuntimePath -CompilerRoot $runtime.CompilerRoot
        if ($Client -and -not $env:EMACS_SERVER_FILE) {
            $env:EMACS_SERVER_FILE = Join-Path $env:USERPROFILE '.config\emacs\server\server'
        }
        if ($Client) { $env:ALTERNATE_EDITOR = $null }
        if (-not $Gui -and -not $daemon) {
            & $executable @Arguments
            if ($LASTEXITCODE -ne 0) { throw "Emacs failed (exit $LASTEXITCODE)." }
            return
        }
        $start = [Diagnostics.ProcessStartInfo]::new($executable)
        $start.UseShellExecute = $false
        foreach ($argument in $Arguments) { $start.ArgumentList.Add($argument) }
        $start.CreateNoWindow = $daemon
        $process = [Diagnostics.Process]::Start($start)
        try {
            # Wait for the launcher, not runemacs.exe's long-lived child.
            if (-not $daemon) {
                $process.WaitForExit()
                $global:LASTEXITCODE = $process.ExitCode
                if ($process.ExitCode -ne 0) { throw "Emacs failed (exit $($process.ExitCode))." }
            } else { $process.Id }
        } finally { $process.Dispose() }
    } finally {
        $env:PATH = $path
        $env:EMACS_NATIVE_COMP_ROOT = $compiler
        $env:EMACS_SERVER_FILE = $serverFile
        $env:ALTERNATE_EDITOR = $alternateEditor
        [void](Set-DotfilesEmacsDllDirectory -Directory $dllDirectory)
    }
}

function Invoke-DotfilesDoomClient {
    param(
        [string]$ClientPath,
        [string]$ServerFile,
        [string]$Expression = '(emacs-pid)',
        [int]$TimeoutMilliseconds = 5000,
        [switch]$AllowUnavailable
    )
    if (-not (Test-Path -LiteralPath $ServerFile -PathType Leaf)) {
        if ($AllowUnavailable) { return $null }
        throw "Doom server file is missing: $ServerFile. No daemon was stopped or started."
    }
    $start = [Diagnostics.ProcessStartInfo]::new($ClientPath)
    $start.UseShellExecute = $false
    $start.CreateNoWindow = $true
    $start.RedirectStandardOutput = $true
    $start.RedirectStandardError = $true
    [void]$start.Environment.Remove('ALTERNATE_EDITOR')
    # Windows can report success after a failing alternate editor; omit fallback entirely.
    foreach ($argument in @('--server-file', $ServerFile, '--eval', $Expression)) {
        $start.ArgumentList.Add($argument)
    }
    $process = [Diagnostics.Process]::Start($start)
    $output = $process.StandardOutput.ReadToEndAsync()
    $errors = $process.StandardError.ReadToEndAsync()
    try {
        if (-not $process.WaitForExit($TimeoutMilliseconds)) {
            Stop-Process -Id $process.Id -ErrorAction Stop
            throw 'Doom client timed out. The daemon may still be busy; no additional daemon was started.'
        }
        $reply = $output.GetAwaiter().GetResult().Trim()
        $diagnostic = $errors.GetAwaiter().GetResult()
        if ($process.ExitCode -eq 0) { return $reply }
        if (-not $AllowUnavailable) {
            throw "Doom client failed (exit $($process.ExitCode)): $diagnostic"
        }
        Write-Verbose "Doom server connection failed: $diagnostic"
        return $null
    } finally { $process.Dispose() }
}

function Test-DotfilesDoomServer {
    param([string]$ClientPath, [string]$ServerFile, [int]$TimeoutMilliseconds = 120000)
    $reply = Invoke-DotfilesDoomClient -ClientPath $ClientPath -ServerFile $ServerFile `
        -TimeoutMilliseconds $TimeoutMilliseconds -AllowUnavailable
    if ($null -eq $reply) { return $false }
    if ($reply -notmatch '^\d+$') { throw "Unexpected Doom server reply: $reply" }
    return $true
}

function Open-DotfilesDoom {
    param([int]$StartupTimeoutSeconds = 120, [string[]]$Paths = @(), [switch]$EnsureOnly)
    $files = @($Paths | ForEach-Object {
        $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($_)
    })
    $runtime = Get-DotfilesEmacsRuntime
    foreach ($clientPath in @($runtime.Client, $runtime.GuiClient)) {
        if (-not (Test-Path -LiteralPath $clientPath -PathType Leaf)) {
            throw "Emacs client is missing: $clientPath. Run scripts\build-emacs-windows.ps1."
        }
    }
    $doomDirectory = Join-Path $env:USERPROFILE '.config\emacs'
    if (-not (Test-Path -LiteralPath "$doomDirectory\early-init.el" -PathType Leaf)) {
        throw "Doom is not set up at $doomDirectory. Run install.ps1 first."
    }
    $serverFile = Join-Path $doomDirectory 'server\server'
    $userId = [Security.Principal.WindowsIdentity]::GetCurrent().User.Value
    $mutex = [Threading.Mutex]::new($false, "Local\DotfilesDoom-$userId")
    $locked = $false
    $daemon = $null
    try {
        try { $locked = $mutex.WaitOne($StartupTimeoutSeconds * 1000) }
        catch [Threading.AbandonedMutexException] { $locked = $true }
        if (-not $locked) { throw 'Another Doom launch is still in progress. Try again after it finishes.' }
        $timeoutMilliseconds = [Math]::Max(1, $StartupTimeoutSeconds * 1000)
        if (-not (Test-DotfilesDoomServer -ClientPath $runtime.Client -ServerFile $serverFile -TimeoutMilliseconds $timeoutMilliseconds)) {
            $daemonId = Invoke-DotfilesEmacs -Arguments @('--daemon', "--init-directory=$doomDirectory")
            $daemon = [Diagnostics.Process]::GetProcessById($daemonId)
            $startup = [Diagnostics.Stopwatch]::StartNew()
            while ($true) {
                $remaining = $StartupTimeoutSeconds * 1000 - $startup.ElapsedMilliseconds
                if ($remaining -le 0) {
                    throw 'Doom daemon startup timed out. Check Emacs before retrying; no additional daemon was started.'
                }
                if (Test-DotfilesDoomServer -ClientPath $runtime.Client -ServerFile $serverFile -TimeoutMilliseconds $remaining) {
                    break
                }
                if ($daemon.HasExited) {
                    throw "Doom daemon exited before its server became ready (exit $($daemon.ExitCode)). Run scripts\invoke-doom.ps1 -Command doctor."
                }
                Start-Sleep -Milliseconds 250
            }
        }
        if (-not $EnsureOnly) {
            Invoke-DotfilesEmacs -Client -Gui -Arguments (
                @('--server-file', $serverFile, '--reuse-frame', '--no-wait', '--') + $files)
        }
    } finally {
        if ($daemon) { $daemon.Dispose() }
        if ($locked) { $mutex.ReleaseMutex() }
        $mutex.Dispose()
    }
}

function ConvertTo-DotfilesWindowsCommandLine {
    param([string[]]$Arguments)
    (@($Arguments | ForEach-Object {
        $quoted = [regex]::Replace($_, '(\\*)"', '$1$1\"')
        '"' + [regex]::Replace($quoted, '(\\+)$', '$1$1') + '"'
    })) -join ' '
}

function Test-DotfilesEmacsNoInitArguments {
    param([string[]]$Arguments)
    foreach ($argument in $Arguments) {
        if ($argument -ceq '--') { break }
        if ($argument -cin @('-q', '-Q', '--no-init-file', '--quick')) { return $true }
    }
    return $false
}

function Open-DotfilesEmacs {
    param([string[]]$Arguments)
    Invoke-DotfilesManagedEmacs -Arguments $Arguments -Gui
}

function Invoke-DotfilesManagedEmacs {
    param([switch]$Client, [switch]$Gui, [string[]]$Arguments = @())
    $name = if ($Client) { if ($Gui) { 'emacsclientw.exe' } else { 'emacsclient.exe' } }
        elseif ($Gui) { 'doom-launcher.exe' } else { 'emacs.exe' }
    $launcher = Get-Command doom-launcher.exe -CommandType Application -ErrorAction Stop
    $path = Join-Path (Split-Path $launcher.Source) $name
    if (-not (Test-Path -LiteralPath $path -PathType Leaf)) { throw 'Managed Emacs activation is incomplete. Run install.ps1.' }
    & $path @Arguments
    if ($LASTEXITCODE -ne 0) { throw "Managed Emacs failed (exit $LASTEXITCODE)." }
}

function Get-DotfilesDoomClientConfiguration {
    param([string]$DesktopLauncher)
    $runtime = Get-DotfilesEmacsRuntime
    foreach ($client in @($runtime.Client, $runtime.GuiClient)) {
        if (-not (Test-Path -LiteralPath $client -PathType Leaf)) {
            throw "The accepted Emacs client is missing: $client. Run scripts\build-emacs-windows.ps1."
        }
    }
    $doom = Join-Path $env:USERPROFILE '.config\emacs'
    if (-not (Test-Path -LiteralPath "$doom\early-init.el" -PathType Leaf)) {
        throw "Doom is not set up at $doom. Run install.ps1 first."
    }
    if (-not $DesktopLauncher) {
        $command = Get-Command doom-launcher.exe -CommandType Application -ErrorAction SilentlyContinue
        if ($command) { $DesktopLauncher = $command.Source }
    }
    if (-not $DesktopLauncher -or -not (Test-Path -LiteralPath $DesktopLauncher -PathType Leaf)) {
        throw 'The console-free Doom launcher is missing. Run install.ps1.'
    }
    $filesystem = New-Object -ComObject Scripting.FileSystemObject
    $icon = Join-Path (Split-Path $DesktopLauncher) 'doom-emacs.ico'
    $shortDesktopLauncher = $filesystem.GetFile($DesktopLauncher).ShortPath
    [pscustomobject]@{
        Target = $DesktopLauncher
        Arguments = @()
        Icon = $icon
        IconResource = "$($filesystem.GetFile($icon).ShortPath),0"
        AppId = 'Dotfiles.DoomEmacs'
        RelaunchCommand = ConvertTo-DotfilesWindowsCommandLine @(
            $shortDesktopLauncher
        )
        NativeClient = $true
        DesktopLauncher = $DesktopLauncher
        DesktopArguments = @()
    }
}

function Set-DotfilesEmacsActivation {
    [CmdletBinding(SupportsShouldProcess)]
    param([Parameter(Mandatory)][string]$DesktopLauncher)
    . "$PSScriptRoot\install-state.ps1"
    $runtime = Get-DotfilesEmacsRuntime
    foreach ($path in @($runtime.Client, $runtime.GuiClient, $runtime.GuiExecutable)) {
        if (-not (Test-Path -LiteralPath $path -PathType Leaf)) { throw "Accepted Emacs activation executable is missing: $path" }
    }
    $directory = Split-Path $DesktopLauncher
    $icon = Join-Path (Split-Path (Split-Path $runtime.Executable)) 'share\icons\hicolor\scalable\apps\emacs.ico'
    if (-not (Test-Path -LiteralPath $icon -PathType Leaf)) { throw "Accepted Emacs icon is missing: $icon" }
    $iconTarget = Join-Path $directory 'doom-emacs.ico'
    if (-not $PSCmdlet.ShouldProcess($directory, 'Reconcile stable Emacs activation manifest and icon')) { return }
    if (-not (Test-Path -LiteralPath $iconTarget -PathType Leaf) -or
        (Get-FileHash -LiteralPath $icon).Hash -cne (Get-FileHash -LiteralPath $iconTarget).Hash) {
        Copy-Item -LiteralPath $icon -Destination $iconTarget -Force -ErrorAction Stop
    }
    $fields = @('dotfiles-emacs-1', (Join-Path $PSHOME 'pwsh.exe'), (Join-Path $PSScriptRoot 'emacs-windows.ps1'),
        $runtime.Executable, $runtime.GuiExecutable, $runtime.Client, $runtime.CompilerRoot,
        ($runtime.NativeCompilation -ne $false).ToString().ToLowerInvariant(),
        (Join-Path $env:USERPROFILE '.config\emacs\server\server'))
    [void](Set-DotfilesInstallContent -Path (Join-Path $directory 'doom-launcher.paths') -Content (($fields -join "`n") + "`n"))
}

function Set-DotfilesEmacsDllDirectory {
    param([AllowNull()][string]$Directory)
    if (-not ('Dotfiles.EmacsDllDirectory' -as [type])) {
        Add-Type -TypeDefinition @'
using System;
using System.ComponentModel;
using System.Runtime.InteropServices;
using System.Text;
namespace Dotfiles {
    public static class EmacsDllDirectory {
        [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
        private static extern uint GetDllDirectory(uint size, StringBuilder path);
        [DllImport("kernel32.dll", CharSet = CharSet.Unicode, SetLastError = true)]
        private static extern bool SetDllDirectory(string path);
        public static string Swap(string directory) {
            var previous = new StringBuilder(32768);
            uint length = GetDllDirectory((uint)previous.Capacity, previous);
            if (length == 0 && Marshal.GetLastWin32Error() != 0)
                throw new Win32Exception(Marshal.GetLastWin32Error());
            if (length >= previous.Capacity)
                throw new InvalidOperationException("Emacs DLL search directory is too long.");
            if (!SetDllDirectory(directory))
                throw new Win32Exception(Marshal.GetLastWin32Error());
            return length == 0 ? null : previous.ToString();
        }
    }
}
'@
    }
    $value = if ($Directory) { $Directory } else { $null }
    [Dotfiles.EmacsDllDirectory]::Swap($value)
}

function Get-DotfilesEmacsRuntimePath {
    param(
        [Parameter(Mandatory)][string]$CompilerRoot,
        [string]$Path = (Get-DotfilesProcessPath)
    )
    $bin = Join-Path $CompilerRoot 'bin'
    $normalize = { param($entry) $entry.Trim().Trim('"').Replace('/', '\').TrimEnd('\') }
    $key = & $normalize $bin
    (@($Path -split ';' | Where-Object { $_ -and (& $normalize $_) -ine $key }) + $bin) -join ';'
}

function Get-DotfilesProcessPath {
    $persistent = @(
        [Environment]::GetEnvironmentVariable('PATH', 'Machine') -split ';'
        [Environment]::GetEnvironmentVariable('PATH', 'User') -split ';'
    ) | Where-Object { $_ }
    if (-not $persistent) { return $env:PATH }
    $normalize = { param($entry) $entry.Trim().TrimEnd('\').ToLowerInvariant() }
    $persistentKeys = @($persistent | ForEach-Object { & $normalize $_ })
    $processOnly = @($env:PATH -split ';' | Where-Object {
        $_ -and (& $normalize $_) -notin $persistentKeys
    })
    $seen = @{}
    (@($processOnly) + @($persistent) | Where-Object {
        $key = & $normalize $_
        if (-not $seen.ContainsKey($key)) { $seen[$key] = $true; $true }
    }) -join ';'
}

if ($MyInvocation.InvocationName -ne '.') {
    $ErrorActionPreference = 'Stop'
    if ($EnsureDoom) {
        Open-DotfilesDoom -EnsureOnly
    } elseif ($DoomClient) {
        Open-DotfilesEmacs -Arguments (@($EmacsArguments) + @($args))
    } else {
        Invoke-DotfilesManagedEmacs -Client:$Client -Gui:$Gui -Arguments (@($EmacsArguments) + @($args))
    }
}
