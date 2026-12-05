#Requires -Version 7.3
param([string]$LauncherDirectory = (Join-Path $PSScriptRoot '..\tools\doom-launcher\target\debug'))

$ErrorActionPreference = 'Stop'
$fixture = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-native-emacs-$([guid]::NewGuid().ToString('N'))"
$process = $null
try {
    [void][IO.Directory]::CreateDirectory($fixture)
    foreach ($name in @('doom-launcher', 'emacs', 'runemacs', 'emacsclient', 'emacsclientw')) {
        $source = Join-Path $LauncherDirectory "$name.exe"
        if (-not (Test-Path -LiteralPath $source)) { throw 'Run cargo build for tools\doom-launcher before this test.' }
        Copy-Item -LiteralPath $source -Destination $fixture
    }
    $probe = Join-Path $fixture 'probe.rs'
    $fake = Join-Path $fixture 'accepted client.exe'
    $resultPath = Join-Path $fixture 'calls.txt'
    $server = Join-Path $fixture 'server'
    $scriptPath = Join-Path $fixture 'bootstrap with spaces.ps1'
    $bootstrapCalls = Join-Path $fixture 'bootstrap.txt'
    $childPidPath = Join-Path $fixture 'child-pid.txt'
    Set-Content -LiteralPath $probe @'
use std::{env,fs,io::Write};
#[cfg(windows)]
#[link(name="kernel32")]
extern "system" {
    fn GetConsoleWindow() -> isize;
    fn GetDllDirectoryW(size: u32, path: *mut u16) -> u32;
}
fn main() {
    let args: Vec<_> = env::args().skip(1).collect();
    if args.first().map(|arg|arg.as_str())==Some("--hold-startup-log") {
        std::thread::sleep(std::time::Duration::from_secs(60));
        return;
    }
    let path=env::var("DOTFILES_TEST_CALLS").unwrap();
    let compiler=std::path::PathBuf::from(env::var_os("DOTFILES_TEST_COMPILER_BIN").unwrap());
    let paths: Vec<_>=env::split_paths(&env::var_os("PATH").unwrap()).collect();
    assert_eq!(paths.last(),Some(&compiler));
    assert_eq!(paths.iter().filter(|path| **path==compiler).count(),1);
    let mut directory = [0u16; 32768];
    let length = unsafe { GetDllDirectoryW(directory.len() as u32, directory.as_mut_ptr()) };
    assert_eq!(std::path::PathBuf::from(String::from_utf16(&directory[..length as usize]).unwrap()),compiler);
    let mut file=fs::OpenOptions::new().create(true).append(true).open(path).unwrap();
    let console=unsafe { GetConsoleWindow() };
    writeln!(file,"console={console};alternate={};args={}",env::var("ALTERNATE_EDITOR").unwrap_or_default(),args.join("|")).unwrap();
    if args.iter().any(|arg| arg=="--eval" || arg=="-e") {
        if let Some(pair)=args.windows(2).filter(|pair|pair[0]=="--server-file" || pair[0]=="-f").last() {
            if !fs::exists(&pair[1]).unwrap() { std::process::exit(7); }
        }
        println!("4242");
    }
}
'@
    & rustc --edition 2021 --crate-name accepted_client $probe -o $fake
    if ($LASTEXITCODE -ne 0) { throw 'Could not compile isolated native client fixture.' }
    Set-Content -LiteralPath $scriptPath @'
param([switch]$EnsureDoom)
$ErrorActionPreference = 'Stop'
if (-not $EnsureDoom) { throw 'Bootstrap must ensure the daemon without opening a frame.' }
Add-Type @"
using System;
using System.Runtime.InteropServices;
public static class ConsoleProbe {
    [DllImport("kernel32.dll")] public static extern IntPtr GetConsoleWindow();
}
"@
if ([ConsoleProbe]::GetConsoleWindow() -ne [IntPtr]::Zero) { throw 'Cold startup allocated a PowerShell console.' }
Add-Content -LiteralPath $env:DOTFILES_TEST_BOOTSTRAP 'ensure-only'
$start = [Diagnostics.ProcessStartInfo]::new($env:DOTFILES_TEST_ACCEPTED)
$start.UseShellExecute = $false
$start.CreateNoWindow = $true
$start.ArgumentList.Add('--hold-startup-log')
$child = [Diagnostics.Process]::Start($start)
try { [IO.File]::WriteAllText($env:DOTFILES_TEST_CHILD_PID, $child.Id.ToString()) } finally { $child.Dispose() }
[IO.File]::WriteAllText($env:DOTFILES_TEST_SERVER, 'ready')
'@
    $fields = @('dotfiles-emacs-1', (Join-Path $PSHOME 'pwsh.exe'), $scriptPath, $fake, $fake, $fake, $fixture, 'false', $server)
    [IO.File]::WriteAllText((Join-Path $fixture 'doom-launcher.paths'), (($fields -join "`n") + "`n"))
    function Invoke-NativeFixture {
        param([string]$Name, [string[]]$Arguments, [int]$Expected = 0)
        $start = [Diagnostics.ProcessStartInfo]::new((Join-Path $fixture "$Name.exe"))
        $start.UseShellExecute = $false
        $start.RedirectStandardOutput = $true
        $start.RedirectStandardError = $true
        $start.Environment['DOTFILES_TEST_CALLS'] = $resultPath
        $start.Environment['DOTFILES_TEST_SERVER'] = $server
        $start.Environment['DOTFILES_TEST_BOOTSTRAP'] = $bootstrapCalls
        $start.Environment['DOTFILES_TEST_ACCEPTED'] = $fake
        $start.Environment['DOTFILES_TEST_CHILD_PID'] = $childPidPath
        $runtimeBin = Join-Path $fixture 'bin'
        $start.Environment['DOTFILES_TEST_COMPILER_BIN'] = $runtimeBin
        $start.Environment['PATH'] = "$runtimeBin;$env:PATH;$runtimeBin"
        $start.Environment['ALTERNATE_EDITOR'] = 'must-not-launch'
        [void]$start.Environment.Remove('EMACS_SERVER_FILE')
        foreach ($argument in $Arguments) { $start.ArgumentList.Add($argument) }
        $process = [Diagnostics.Process]::Start($start)
        try {
            $output = $process.StandardOutput.ReadToEndAsync()
            $errors = $process.StandardError.ReadToEndAsync()
            if (-not $process.WaitForExit(15000)) { Stop-Process -Id $process.Id; throw 'Native fixture timed out (possibly inherited startup pipes).' }
            $text = $output.GetAwaiter().GetResult()
            $diagnostic = $errors.GetAwaiter().GetResult()
            if ($process.ExitCode -ne $Expected) { throw "Unexpected $Name exit $($process.ExitCode): $diagnostic" }
            return $text
        } finally { $process.Dispose() }
    }
    Invoke-NativeFixture emacsclient @('-e', '(emacs-pid)') -Expected 7 | Out-Null
    if (Test-Path -LiteralPath $bootstrapCalls) { throw 'Unavailable evaluation started a daemon.' }
    Invoke-NativeFixture doom-launcher @('C:\space path\', 'say "hi"', '--', '-q') | Out-Null
    $child = Get-Process -Id ([int](Get-Content -LiteralPath $childPidPath)) -ErrorAction Stop
    if ($child.HasExited) { throw 'Cold-start frontend waited for the daemon child instead of only its bootstrap.' }
    $child.Dispose()
    if (@(Get-Content -LiteralPath $bootstrapCalls).Count -ne 1) { throw 'Cold activation did not bootstrap exactly once.' }
    $lines = @(Get-Content -LiteralPath $resultPath)
    if ($lines[-1] -notlike '*console=0;alternate=;args=*--reuse-frame|--no-wait|C:\space path\|say "hi"|--|-q') {
        throw 'GUI activation allocated a console, inherited a fallback, or changed file arguments.'
    }
    foreach ($name in @('doom-launcher', 'runemacs', 'emacs', 'emacsclientw')) {
        $arguments = if ($name -eq 'emacsclientw') { @('-n', 'file.org') } else { @('file.org') }
        Invoke-NativeFixture $name $arguments | Out-Null
    }
    if (@(Get-Content -LiteralPath $bootstrapCalls).Count -ne 1) { throw 'A warm native frontend started PowerShell.' }
    if ((Invoke-NativeFixture emacsclient @('-e', '(emacs-pid)')).Trim() -cne '4242') { throw 'Console evaluation lost output.' }
    Invoke-NativeFixture emacs @('-Q', '--batch', '--eval', '(emacs-pid)') | Out-Null
    if ((Get-Content -LiteralPath $resultPath)[-1] -notlike '*args=-Q|--batch|--eval|(emacs-pid)') { throw 'Explicit standalone flags were changed.' }
    Invoke-NativeFixture emacs @('--debug-init') -Expected 1 | Out-Null
    Invoke-NativeFixture emacsclient @('-aemacs', 'file.org') -Expected 1 | Out-Null
    Write-Host 'PASS: shared native entry points, no-console cold bootstrap, warm reuse, literal files, connect-only evaluation, standalone flags and bypass rejection'
} finally {
    if ($process) { $process.Dispose() }
    if ($childPidPath -and (Test-Path -LiteralPath $childPidPath)) {
        $child = Get-Process -Id ([int](Get-Content -LiteralPath $childPidPath)) -ErrorAction SilentlyContinue
        if ($child) {
            try {
                if ($child.Path -cne $fake) { throw 'Native fixture child PID was reused; refusing to stop it.' }
                Stop-Process -Id $child.Id -ErrorAction Stop
                [void]$child.WaitForExit(5000)
            } finally { $child.Dispose() }
        }
    }
    if (Test-Path -LiteralPath $fixture) { Remove-Item -LiteralPath $fixture -Recurse -Force }
}
