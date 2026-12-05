#Requires -Version 7.3
param([switch]$Doom)

$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\emacs-windows.ps1"
function Assert-True($condition, $message) {
    if (-not $condition) { throw $message }
}

if ($Doom) {
    $runtime = Get-DotfilesEmacsRuntime
    $server = "dotfiles-smoke-$PID-$([guid]::NewGuid().ToString('N').Substring(0, 8))"
    $serverFile = Join-Path $env:USERPROFILE ".config\emacs\server\$server"
    $daemon = $null
    try {
        $daemon = Get-Process -Id (Invoke-DotfilesEmacs -Arguments @("--daemon=$server"))
        $deadline = (Get-Date).AddSeconds(180)
        $ready = $false
        do {
            Start-Sleep -Seconds 1
            if (Test-Path -LiteralPath $serverFile) {
                $reply = & $runtime.Client -f $serverFile --eval '(emacs-pid)' 2>&1
                if ($LASTEXITCODE -eq 0) { $ready = $true; break }
            }
        } until ((Get-Date) -ge $deadline)
        Assert-True $ready "Owned smoke daemon did not become ready: $reply"
        $probe = @'
(progn
  (unless (and (not init-file-had-error) (bound-and-true-p doom-init-time)
               (featurep 'doom) (> (hash-table-count doom-modules) 20))
    (error "Doom did not initialize"))
  (let ((ghostel-module-auto-install nil))
    (require 'ghostel)
    (unless (featurep 'ghostel-module) (error "Ghostel module did not load")))
  (let ((frame (make-frame '((window-system . w32) (visibility . nil)))))
    (unwind-protect
        (with-selected-frame frame
          (unless (and (display-graphic-p)
                       (image-size (create-image "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"2\" height=\"3\"/>" 'svg t) t))
            (error "Windows GUI/SVG failed")))
      (delete-frame frame t)))
  (list :pid (emacs-pid) :version emacs-version :native (native-comp-available-p)
        :ghostel (featurep 'ghostel-module) :modules (hash-table-count doom-modules)))
'@
        & $runtime.Client -f $serverFile --eval $probe
        Assert-True ($LASTEXITCODE -eq 0) 'Doom/Ghostel/GUI smoke check failed'
        Write-Host 'PASS: separate Doom/Ghostel/GUI smoke check'
    } finally {
        if (Test-Path -LiteralPath $serverFile) {
            & $runtime.Client -f $serverFile --eval '(kill-emacs)'
            if ($LASTEXITCODE -ne 0) { Write-Warning 'Owned smoke daemon refused graceful shutdown.' }
        }
        if ($daemon) {
            if (-not $daemon.WaitForExit(30000)) { Stop-Process -Id $daemon.Id -ErrorAction Stop }
            $daemon.Dispose()
        }
    }
    return
}

$fixture = Join-Path ([IO.Path]::GetTempPath()) ("dotfiles-emacs-" + [guid]::NewGuid().ToString('N'))
$originalExit = $global:LASTEXITCODE
New-Item -ItemType Directory -Path "$fixture\scripts", "$fixture\.build\emacs" -Force | Out-Null
try {
    Copy-Item "$PSScriptRoot\build-emacs-windows.ps1", "$PSScriptRoot\build-emacs-windows.sh",
        "$PSScriptRoot\test-emacs-windows.el", "$PSScriptRoot\emacs-windows.ps1",
        "$PSScriptRoot\windows-architecture.ps1" "$fixture\scripts"
    & {
        . "$fixture\scripts\build-emacs-windows.ps1"
        function Get-DotfilesWindowsArchitecture { 'x64' }
        $root = Join-Path $fixture '.build\emacs'
        $msys = Join-Path $root 'msys64'
        New-Item -ItemType Directory -Path "$msys\usr\bin" -Force | Out-Null
        New-Item -ItemType File -Path "$msys\usr\bin\bash.exe", "$msys\.dotfiles-initialized" | Out-Null
        $accepted = Join-Path $root 'accepted.json'
        $oldExe = Join-Path $root 'old.exe'
        Set-Content $oldExe 'original'
        $script:calls = @()
        function Test-Inventory { $global:LASTEXITCODE = 0; 'fixture-package 1.0' }
        function Get-CimInstance {
            if ($case -eq 'in-use') { [pscustomobject]@{ ExecutablePath = "$root\old.exe" } }
        }
        function Invoke-EmacsBuildStage {
            param($Stage, $Extra)
            $script:calls += $Stage
            if ($Stage -eq 'dependencies') { Set-Variable bash 'Test-Inventory' -Scope 1 }
            if ($Stage -eq 'source') {
                if ($case -eq 'initial') {
                    $script:baseline = @{
                        identity = 'original-build-identity'
                        sourceRevision = $configuration.sourceRevision
                        configureOptions = @($configuration.configureOptions)
                        recipeVersion = $configuration.recipeVersion
                        validationHash = $validationHash
                        packages = @($inventory)
                        compilerRoot = $compilerRoot
                        validatedAt = [datetime]::UtcNow.ToString('o')
                    }
                }
                throw 'Fixture stops before source/build'
            }
            if ($Stage -eq 'update' -and $case -eq 'failed-update') { throw 'Fixture update failure' }
        }
        function Invoke-BuildNative {
            param($Executable, $Arguments)
            $script:calls += 'validate'
            if ($case -eq 'validation-fails') { throw 'Fixture validation failure' }
        }
        foreach ($case in @('initial', 'cached', 'orchestration-changed', 'tests-changed', 'legacy',
            'validation-fails', 'source-changed', 'options-changed', 'toolchain-changed', 'compiler-changed', 'toolchain-reinitialized',
            'recipe-changed', 'corrupt', 'rebuild', 'update', 'in-use', 'failed-update')) {
            $script:calls = @()
            $script:msysRestartRequested = $false
            $beforePath = $env:PATH
            $beforeMsystem = $env:MSYSTEM
            if ($case -ne 'initial') {
                Set-Content $oldExe 'original'
                $receipt = $script:baseline.Clone()
                $receipt.executable = $oldExe
                $receipt.executableSha256 = (Get-FileHash $oldExe).Hash
                $receipt.validationHash = (Get-FileHash "$fixture\scripts\test-emacs-windows.el").Hash
                switch ($case) {
                    'source-changed' { $receipt.sourceRevision = '0' * 40 }
                    'options-changed' { $receipt.configureOptions = @('--without-modules') }
                    'toolchain-changed' { $receipt.packages = @('fixture-package 0.1') }
                    'compiler-changed' { $receipt.compilerRoot = "$fixture\other-compiler" }
                    'toolchain-reinitialized' { $receipt.validatedAt = '2000-01-01T00:00:00Z' }
                    'recipe-changed' { $receipt.recipeVersion = 0 }
                    'legacy' { $receipt.Remove('recipeVersion'); $receipt.Remove('validationHash') }
                    'validation-fails' { $receipt.validationHash = 'older-checks' }
                }
                $receipt | ConvertTo-Json | Set-Content $accepted
            }
            if ($case -eq 'orchestration-changed') {
                Add-Content "$fixture\scripts\build-emacs-windows.ps1" '# orchestration-only refactor'
                Add-Content "$fixture\scripts\build-emacs-windows.sh" '# comment-only change'
            }
            if ($case -eq 'tests-changed') { Add-Content "$fixture\scripts\test-emacs-windows.el" ';; additional checks' }
            if ($case -eq 'corrupt') { Set-Content $oldExe 'corrupted' }
            $beforeReceipt = if (Test-Path $accepted) { Get-Content $accepted -Raw }
            $failure = $null
            try { Invoke-EmacsBuild -Rebuild:($case -eq 'rebuild') -UpdateTools:($case -in @('update', 'in-use', 'failed-update')) }
            catch { $failure = $_ }
            $revalidated = $case -in @('tests-changed', 'legacy')
            Assert-True (($null -eq $failure) -eq ($case -in @('cached', 'orchestration-changed') -or $revalidated)) "Unexpected $case result: $failure"
            if ($case -in @('cached', 'orchestration-changed')) {
                Assert-True (($script:calls -join ',') -eq 'dependencies') 'Cache did not skip source/build'
            } elseif ($revalidated -or $case -eq 'validation-fails') {
                Assert-True (($script:calls -join ',') -eq 'dependencies,validate') 'Changed tests rebuilt Emacs instead of revalidating'
                if ($revalidated) {
                    $after = Get-Content $accepted -Raw | ConvertFrom-Json
                    Assert-True ($after.identity -eq $receipt.identity -and $after.executable -eq $oldExe) 'Revalidation rewrote build provenance'
                    $script:calls = @()
                    $beforeReceipt = Get-Content $accepted -Raw
                    Invoke-EmacsBuild
                    Assert-True (($script:calls -join ',') -eq 'dependencies') 'Revalidation did not make the next run a no-op'
                }
            } elseif ($case -eq 'in-use') {
                Assert-True ($script:calls.Count -eq 0) 'Updated an in-use compiler'
            } elseif ($case -eq 'failed-update') {
                Assert-True (-not (Test-Path "$msys\.dotfiles-initialized")) 'Failed update still marked initialized'
            } else {
                $expected = if ($case -eq 'update') { 'update,update,dependencies,source' } else { 'dependencies,source' }
                Assert-True (($script:calls -join ',') -eq $expected) 'Unexpected build order'
            }
            Assert-True ($env:PATH -eq $beforePath -and $env:MSYSTEM -eq $beforeMsystem) 'Builder leaked its environment'
            if ($beforeReceipt) {
                Assert-True ((Get-Content $accepted -Raw) -eq $beforeReceipt) 'Failed/skipped build replaced acceptance'
            }
            Write-Host "PASS: build $case"
        }
        New-Item -ItemType File -Path "$msys\.dotfiles-initialized" -Force | Out-Null
        $case = 'pending'
        function Invoke-EmacsBuildStage {
            param($Stage, $Extra)
            $script:calls += $Stage
            if ($Stage -eq 'dependencies') { Set-Variable bash 'Test-Inventory' -Scope 1 }
            if ($Stage -eq 'build') {
                New-Item -ItemType Directory -Path "$($Extra[0])\install\bin" -Force | Out-Null
                Set-Content -LiteralPath "$($Extra[0])\install\bin\emacs.exe" 'completed candidate'
            }
        }
        function Invoke-BuildNative {
            param($Executable, $Arguments)
            $script:calls += 'validate'
            throw 'Fixture TLS validation failure'
        }
        $beforeReceipt = Get-Content $accepted -Raw
        foreach ($attempt in @('first', 'retry', 'changed-tests', 'changed-inputs', 'corrupt', 'reinitialized', 'forced')) {
            $pendingPath = Join-Path $root 'pending.json'
            if ($attempt -eq 'changed-tests') {
                Add-Content "$fixture\scripts\test-emacs-windows.el" ';; fixed TLS state'
            }
            if ($attempt -in @('changed-inputs', 'corrupt', 'reinitialized')) {
                $pending = Get-Content $pendingPath -Raw | ConvertFrom-Json
                switch ($attempt) {
                    'changed-inputs' { $pending.identity = 'different-recipe' }
                    'corrupt' { Set-Content -LiteralPath $pending.executable 'corrupted candidate' }
                    'reinitialized' { $pending.completedAt = '2000-01-01T00:00:00Z' }
                }
                $pending | ConvertTo-Json | Set-Content $pendingPath
            }
            $script:calls = @()
            $failure = $null
            try { Invoke-EmacsBuild -Rebuild:($attempt -eq 'forced') } catch { $failure = $_ }
            Assert-True ($failure -match 'Fixture TLS validation failure') "Unexpected pending $attempt failure: $failure"
            $expected = if ($attempt -in @('retry', 'changed-tests')) {
                'dependencies,validate'
            } else {
                'dependencies,source,build,validate'
            }
            Assert-True (($script:calls -join ',') -eq $expected) "Unexpected pending $attempt stages: $script:calls"
            Assert-True (Test-Path $pendingPath) 'Validation failure lost the completed candidate'
            Assert-True ((Get-Content $accepted -Raw) -eq $beforeReceipt) 'Pending candidate replaced accepted build'
            Write-Host "PASS: pending candidate $attempt"
        }
        Remove-Item -LiteralPath $msys -Recurse -Force
        function Invoke-WebRequest {
            param($Uri, $OutFile)
            Set-Content -LiteralPath $OutFile 'not the pinned bootstrap'
        }
        $failed = $false
        try { Invoke-EmacsBuild } catch { $failed = $_ -match 'SHA-256 mismatch' }
        Assert-True $failed 'Corrupt cached bootstrap was not rejected before extraction'
        $lock = [IO.File]::Open("$root\build.lock", 'Open', 'ReadWrite', 'None')
        try {
            $failed = $false
            try { Invoke-EmacsBuild } catch { $failed = $_.Exception.InnerException -is [IO.IOException] }
            Assert-True $failed 'Concurrent build was not refused'
        } finally { $lock.Dispose() }
        Write-Host 'PASS: bootstrap hash and exclusive build lock'
    }
    & {
        . "$fixture\scripts\build-emacs-windows.ps1"
        function Get-DotfilesWindowsArchitecture { 'arm64' }
        $root = Join-Path $fixture '.build\emacs'
        $msys = Join-Path $root 'msys-arm64'
        New-Item -ItemType Directory -Path "$msys\usr\bin", "$msys\clangarm64\bin" -Force | Out-Null
        New-Item -ItemType File -Path "$msys\usr\bin\bash.exe", "$msys\.dotfiles-initialized" | Out-Null
        $script:calls = @()
        function Test-Inventory { $global:LASTEXITCODE = 0; 'native-fixture-package 1.0' }
        function Save-EmacsSourceInput {
            param($Inputs, $Directory)
            Assert-True ($Inputs.Count -eq 4) 'ARM64 portability inputs were not pinned'
            $script:calls += 'inputs'
        }
        function Invoke-EmacsBuildStage {
            param($Stage, $Extra)
            $script:calls += $Stage
            Assert-True ($env:MSYSTEM -eq 'CLANGARM64') 'ARM64 build selected an emulated compiler'
            Assert-True ($compilerRoot -eq "$msys\clangarm64") 'ARM64 build selected the wrong runtime'
            Assert-True ($configuration.configureOptions -contains '--without-native-compilation') 'ARM64 build requires the unfinished JIT toolchain'
            Assert-True ($configuration.configureOptions -contains '--with-tree-sitter') 'ARM64 build lost a required feature'
            if ($Stage -eq 'dependencies') { Set-Variable bash 'Test-Inventory' -Scope 1 }
            if ($Stage -eq 'build') {
                New-Item -ItemType Directory -Path "$($Extra[0])\install\bin" -Force | Out-Null
                Set-Content -LiteralPath "$($Extra[0])\install\bin\emacs.exe" 'completed ARM64 candidate'
            }
        }
        function Invoke-BuildNative {
            param($Executable, $Arguments)
            $script:calls += 'validate'
            Assert-True (($Arguments -join ' ') -match 'expected-architecture "arm64"') 'ARM64 validation did not check architecture'
            Assert-True (($Arguments -join ' ') -match 'require-native-compilation nil') 'ARM64 validation requires native Lisp compilation'
            Assert-True (-not $env:EMACS_NATIVE_COMP_ROOT) 'ARM64 validation inherited an unrelated JIT runtime'
        }
        function Get-EmacsBuildVersion { '31.2' }
        Invoke-EmacsBuild
        Assert-True (($script:calls -join ',') -eq 'dependencies,inputs,source,build,validate') 'ARM64 candidate skipped a build stage'
        Assert-True (-not (Test-Path "$root\pending.json")) 'Accepted ARM64 candidate still marked pending'
        $report = Get-Content "$root\accepted.json" -Raw | ConvertFrom-Json
        Assert-True ($report.architecture -eq 'arm64' -and $report.nativeCompilation -eq $false) 'ARM64 feature policy was not recorded'
        Assert-True ($report.sourceInputs.Count -eq 4) 'ARM64 source provenance was lost'
        $buildReport = Join-Path (Split-Path (Split-Path (Split-Path $report.executable))) 'build.json'
        Assert-True ((Get-Content $buildReport -Raw) -ceq (Get-Content "$root\accepted.json" -Raw)) 'Acceptance differs from the validated build report'
        Write-Host 'PASS: ARM64 recipe, architecture checks, source provenance and validated acceptance'
    }
    & {
        . "$fixture\scripts\build-emacs-windows.ps1"
        function Invoke-WebRequest {
            param($Uri, $OutFile)
            Set-Content -LiteralPath $OutFile 'wrong source input'
        }
        $failed = $false
        try {
            Save-EmacsSourceInput -Inputs @(@{ name = 'test.patch'; uri = 'https://example.invalid/test.patch'; sha256 = '0' * 64 }) `
                -Directory "$fixture\bad-inputs"
        } catch { $failed = $_ -match 'SHA-256 mismatch' }
        Assert-True ($failed -and -not (Test-Path "$fixture\bad-inputs\test.patch")) 'Unverified source input was promoted'
        $cachedInput = "$fixture\bad-inputs\cached.patch"
        Set-Content -LiteralPath $cachedInput 'pinned source input'
        $inputFiles = @(@{ name = 'cached.patch'; uri = 'https://example.invalid/cached.patch'; sha256 = (Get-FileHash $cachedInput).Hash })
        Save-EmacsSourceInput -Inputs $inputFiles -Directory "$fixture\bad-inputs"
        Assert-True ((Get-Content "$fixture\bad-inputs\inputs.sha256") -eq "$($inputFiles[0].sha256)  cached.patch") 'Source input manifest did not select the verified inputs'
        Set-Content -LiteralPath $cachedInput 'tampered source input'
        $failed = $false
        try { Save-EmacsSourceInput -Inputs $inputFiles -Directory "$fixture\bad-inputs" }
        catch { $failed = $_ -match 'Cached Emacs source input SHA-256 mismatch' }
        Assert-True $failed 'Changed cached source input was trusted'
        Write-Host 'PASS: ARM64 source input hash rejection'
    }
    & {
        . "$fixture\scripts\emacs-windows.ps1"
        $receipt = "$fixture\.build\emacs\accepted.json"
        Remove-Item -LiteralPath $receipt
        $failed = $false
        try { Get-DotfilesEmacsRuntime } catch { $failed = $_ -match 'No accepted Emacs build' }
        Assert-True $failed 'Missing build did not fail actionably'
        $hostExe = (Get-Process -Id $PID).Path
        New-Item -ItemType Directory -Path "$fixture\compiler\bin" -Force | Out-Null
        New-Item -ItemType File -Path "$fixture\compiler\bin\libgccjit-0.dll" | Out-Null
        @{ executable = $hostExe; compilerRoot = "$fixture\compiler"; sourceRevision = 'old-but-accepted' } |
            ConvertTo-Json | Set-Content $receipt
        $runtime = Get-DotfilesEmacsRuntime
        Assert-True ($runtime.Executable -eq $hostExe) 'Launch depends on current build configuration'
        Assert-True $runtime.NativeCompilation 'Legacy acceptance lost its native-compilation requirement'
        Remove-Item -LiteralPath "$fixture\compiler\bin\libgccjit-0.dll"
        $failed = $false
        try { Get-DotfilesEmacsRuntime } catch { $failed = $_ -match 'incomplete' }
        Assert-True $failed 'A missing required JIT runtime was ignored'
        @{ executable = $hostExe; compilerRoot = "$fixture\compiler"; nativeCompilation = $false } |
            ConvertTo-Json | Set-Content $receipt
        $runtime = Get-DotfilesEmacsRuntime
        Assert-True (-not $runtime.NativeCompilation) 'ARM64 runtime still requires libgccjit'
        New-Item -ItemType File -Path "$fixture\compiler\bin\libgccjit-0.dll" | Out-Null
        $argumentsFile = "$fixture\arguments.ps1"
        Set-Content $argumentsFile @'
param([string]$PathValue, [string]$QuotedValue, [int]$Result, [string]$ExpectedServer,
      [switch]$WithoutNative, [string]$RuntimeRoot)
if ($PathValue -cne 'C:\space path\' -or $QuotedValue -cne 'say "hi"') { exit 2 }
if ($WithoutNative) {
    if ($env:EMACS_NATIVE_COMP_ROOT -or "$RuntimeRoot\bin" -notin ($env:PATH -split ';')) { exit 3 }
} elseif (-not $env:EMACS_NATIVE_COMP_ROOT -or "$env:EMACS_NATIVE_COMP_ROOT\bin" -notin ($env:PATH -split ';')) { exit 3 }
$runtimeBin = if ($WithoutNative) { "$RuntimeRoot\bin" } else { "$env:EMACS_NATIVE_COMP_ROOT\bin" }
if (($env:PATH -split ';')[-1] -ine $runtimeBin) { exit 5 }
Add-Type 'using System.Text; using System.Runtime.InteropServices; public static class DllDirectoryProbe { [DllImport("kernel32.dll", CharSet=CharSet.Unicode)] public static extern uint GetDllDirectory(uint size, StringBuilder path); }'
$dllDirectory = [Text.StringBuilder]::new(32768)
[void][DllDirectoryProbe]::GetDllDirectory($dllDirectory.Capacity, $dllDirectory)
if ($dllDirectory.ToString() -ine $runtimeBin) { exit 6 }
if ($ExpectedServer -and $env:EMACS_SERVER_FILE -cne $ExpectedServer) { exit 4 }
'captured-output'
exit $Result
'@
        $script:fixtureNativeCompilation = $true
        function Get-DotfilesEmacsRuntime {
            [pscustomobject]@{
                Executable = $hostExe; GuiExecutable = $hostExe
                Client = $hostExe; GuiClient = $hostExe; CompilerRoot = "$fixture\compiler"
                NativeCompilation = $script:fixtureNativeCompilation
            }
        }
        $arguments = @('-NoProfile', '-File', $argumentsFile, '-PathValue', 'C:\space path\',
            '-QuotedValue', 'say "hi"', '-Result')
        $beforePath = $env:PATH
        $beforeCompiler = $env:EMACS_NATIVE_COMP_ROOT
        $beforeDllDirectory = Set-DotfilesEmacsDllDirectory -Directory $null
        [void](Set-DotfilesEmacsDllDirectory -Directory $beforeDllDirectory)
        $compilerBin = "$fixture\compiler\bin"
        $polluted = "$compilerBin;C:\project\.venv\Scripts;C:\system-python;$($compilerBin.Replace('\', '/').ToUpperInvariant())/"
        $pathOptions = @{ CompilerRoot = "$fixture\compiler" }
        $clean = Get-DotfilesEmacsRuntimePath @pathOptions -Path $polluted
        Assert-True ($clean -ceq "C:\project\.venv\Scripts;C:\system-python;$compilerBin") 'Compiler Python shadows project/system Python'
        Assert-True ($clean -ceq (Get-DotfilesEmacsRuntimePath @pathOptions -Path $clean)) 'Runtime PATH repair is not idempotent'
        foreach ($gui in @($false, $true)) {
            $output = Invoke-DotfilesEmacs -Gui:$gui -Arguments ($arguments + '0')
            if (-not $gui) { Assert-True ($output -eq 'captured-output') 'Console output was lost' }
            $failed = $false
            try { Invoke-DotfilesEmacs -Gui:$gui -Arguments ($arguments + '9') } catch { $failed = $_ -match 'exit 9' }
            Assert-True $failed 'Process failure was hidden'
            Assert-True ($env:PATH -eq $beforePath -and $env:EMACS_NATIVE_COMP_ROOT -eq $beforeCompiler) 'Launcher leaked environment'
            $restoredDllDirectory = Set-DotfilesEmacsDllDirectory -Directory $beforeDllDirectory
            Assert-True ([string]$restoredDllDirectory -ceq [string]$beforeDllDirectory) 'Launcher leaked its DLL search directory'
        }
        $script:fixtureNativeCompilation = $false
        try {
            Invoke-DotfilesEmacs -Arguments ($arguments + @('0', '-WithoutNative', '-RuntimeRoot', "$fixture\compiler")) | Out-Null
            Assert-True ($env:PATH -eq $beforePath -and $env:EMACS_NATIVE_COMP_ROOT -eq $beforeCompiler) 'ARM64 launcher leaked environment'
        } finally { $script:fixtureNativeCompilation = $true }
        $beforeServer = $env:EMACS_SERVER_FILE
        try {
            foreach ($configuredServer in @('', 'C:\custom server\connection')) {
                $env:EMACS_SERVER_FILE = $configuredServer
                $expectedServer = if ($configuredServer) { $configuredServer } else {
                    Join-Path $env:USERPROFILE '.config\emacs\server\server'
                }
                foreach ($gui in @($false, $true)) {
                    Invoke-DotfilesEmacs -Client -Gui:$gui -Arguments (
                        $arguments + @('0', '-ExpectedServer', $expectedServer)) | Out-Null
                    Assert-True ([string]$env:EMACS_SERVER_FILE -ceq $configuredServer) 'Client leaked server discovery settings'
                }
            }
        } finally { $env:EMACS_SERVER_FILE = $beforeServer }
        $env:PATH = "C:\DotfilesSessionFixture;C:\DotfilesSessionFixture\;$env:PATH"
        try {
            $actual = Get-DotfilesProcessPath
            $env:PATH = $actual
            Assert-True ($actual.StartsWith('C:\DotfilesSessionFixture;') -and
                $actual -eq (Get-DotfilesProcessPath)) 'PATH refresh lost session overrides or is not idempotent'
        } finally { $env:PATH = $beforePath }
        Write-Host 'PASS: accepted runtime, console/GUI arguments, output, failures, environment and PATH'
    }
    & {
        . "$fixture\scripts\emacs-windows.ps1"
        $hostExe = (Get-Process -Id $PID).Path
        $previousProfile = $env:USERPROFILE
        $env:USERPROFILE = Join-Path $fixture 'daemon home with spaces'
        $doomDirectory = Join-Path $env:USERPROFILE '.config\emacs'
        New-Item -ItemType Directory -Path $doomDirectory -Force | Out-Null
        New-Item -ItemType File -Path "$doomDirectory\early-init.el" | Out-Null
        $launches = [Collections.Generic.List[object]]::new()
        $probes = [Collections.Generic.Queue[bool]]::new()
        $probeTimeouts = [Collections.Generic.List[int]]::new()
        function Get-DotfilesEmacsRuntime {
            [pscustomobject]@{ Client = $hostExe; GuiClient = $hostExe }
        }
        function Test-DotfilesDoomServer {
            param($ClientPath, $ServerFile, $TimeoutMilliseconds)
            Assert-True ($ServerFile -eq "$doomDirectory\server\server") 'Probe used the wrong Doom server'
            $probeTimeouts.Add($TimeoutMilliseconds)
            return $probes.Dequeue()
        }
        function Invoke-DotfilesEmacs {
            param([switch]$Client, [switch]$Gui, [string[]]$Arguments)
            $launches.Add([pscustomobject]@{ Client = $Client; Gui = $Gui; Arguments = $Arguments })
            if (-not $Client) { return $PID }
        }
        try {
            foreach ($states in @(@($true), @($false, $false, $true))) {
                $launches.Clear()
                $probeTimeouts.Clear()
                foreach ($state in $states) { $probes.Enqueue($state) }
                Open-DotfilesDoom
                Assert-True ($probeTimeouts[0] -eq 120000) 'Existing server was not given the full readiness timeout'
                Assert-True ($launches.Count -eq $(if ($states[0]) { 1 } else { 2 })) 'Doom started an unnecessary daemon or omitted startup'
                $clientLaunch = $launches[$launches.Count - 1]
                Assert-True ($clientLaunch.Client -and $clientLaunch.Gui -and
                    ($clientLaunch.Arguments -join '|') -ceq "--server-file|$doomDirectory\server\server|--reuse-frame|--no-wait|--") 'Doom did not reuse a client on its explicit server'
                if (-not $states[0]) {
                    Assert-True (($launches[0].Arguments -join '|') -ceq "--daemon|--init-directory=$doomDirectory") 'Daemon lost its explicit Doom init directory'
                    Assert-True ($probeTimeouts.Count -eq 3 -and
                        $probeTimeouts[1] -gt 5000 -and $probeTimeouts[1] -le 120000 -and
                        $probeTimeouts[2] -lt $probeTimeouts[1]) 'Cold startup probes did not share the remaining readiness budget'
                }
            }
            $launches.Clear()
            $probes.Enqueue($true)
            Open-DotfilesDoom -Paths @('relative file.txt', "$fixture\folder with spaces\")
            Assert-True (($launches[0].Arguments[-2..-1] -join '|') -ceq
                "$(Join-Path $PWD 'relative file.txt')|$fixture\folder with spaces\") 'File/folder paths were not preserved and resolved in the caller directory'
            $launches.Clear()
            $probes.Enqueue($true)
            Open-DotfilesDoom -Paths @('-q')
            Assert-True ($launches[0].Client -and $launches[0].Arguments[-1] -ceq (Join-Path $PWD '-q')) 'A literal -q filename was treated as a no-init option'
            $launches.Clear()
            $probes.Enqueue($false)
            $failed = $false
            try { Open-DotfilesDoom -StartupTimeoutSeconds 0 } catch { $failed = $_ -match 'timed out' }
            Assert-True ($failed -and $launches.Count -eq 1 -and -not $launches[0].Client) 'Startup timeout was hidden or opened a client too early'
            function Test-DotfilesDoomServer { throw 'Existing server did not respond' }
            $launches.Clear()
            $failed = $false
            try { Open-DotfilesDoom } catch { $failed = $_ -match 'Existing server did not respond' }
            Assert-True ($failed -and $launches.Count -eq 0) 'An unresponsive server triggered a duplicate daemon'
            function Invoke-DotfilesManagedEmacs {
                param([switch]$Gui, [string[]]$Arguments)
                $launches.Add([pscustomobject]@{ Client = $false; Gui = $Gui; Arguments = $Arguments })
            }
            foreach ($option in @('-q', '-Q', '--no-init-file', '--quick')) {
                $launches.Clear()
                Open-DotfilesEmacs -Arguments @($option, 'a file.txt') | Out-Null
                Assert-True ($launches.Count -eq 1 -and $launches[0].Gui -and
                    -not $launches[0].Client -and $launches[0].Arguments[0] -ceq $option) 'Explicit no-init launch was not forwarded to the accepted GUI runtime'
            }
            Write-Host 'PASS: Doom server reuse, cold start, readiness, explicit paths, timeout and unresponsive-server safety'
        } finally { $env:USERPROFILE = $previousProfile }
    }
    & {
        $shortcutRoot = Join-Path $fixture 'shortcut repo with spaces'
        if (-not ('Dotfiles.ShortcutFileIdentity' -as [type])) {
            Add-Type @'
using System;
using System.IO;
using System.Runtime.InteropServices;
namespace Dotfiles {
    public static class ShortcutFileIdentity {
        [StructLayout(LayoutKind.Sequential)] private struct Info {
            public uint Attributes;
            public System.Runtime.InteropServices.ComTypes.FILETIME Created, Accessed, Written;
            public uint Volume, SizeHigh, SizeLow, Links, IndexHigh, IndexLow;
        }
        [DllImport("kernel32", SetLastError=true)]
        private static extern bool GetFileInformationByHandle(Microsoft.Win32.SafeHandles.SafeFileHandle file, out Info info);
        public static string Read(string path) {
            using (var file = File.Open(path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite | FileShare.Delete)) {
                Info info;
                if (!GetFileInformationByHandle(file.SafeFileHandle, out info))
                    throw new System.ComponentModel.Win32Exception(Marshal.GetLastWin32Error());
                return info.Volume + ":" + info.IndexHigh + ":" + info.IndexLow;
            }
        }
    }
}
'@
        }
        $programs = Join-Path $shortcutRoot 'Programs'
        $sendTo = Join-Path $shortcutRoot 'SendTo'
        $taskbar = Join-Path $shortcutRoot 'Taskbar'
        $desktop = Join-Path $shortcutRoot 'Desktop'
        $classes = "HKCU:\Software\DotfilesEmacsTest-$([guid]::NewGuid().ToString('N'))"
        $desktopLauncher = Join-Path $shortcutRoot 'doom launcher.exe'
        $installArguments = @{
            ProgramsDirectory = $programs; SendToDirectory = $sendTo
            TaskbarDirectory = $taskbar; ClassesRoot = $classes
            AppPathsRoot = "$classes\AppPaths"; EnvironmentRoot = "$classes\Environment"
            DesktopDirectory = $desktop
            DesktopLauncher = $desktopLauncher
        }
        $homeDirectory = Join-Path $shortcutRoot 'user home'
        $doomDirectory = Join-Path $homeDirectory '.config\emacs'
        $compiler = Join-Path $shortcutRoot 'compiler'
        $receiptPath = Join-Path $shortcutRoot '.build\emacs\accepted.json'
        $previousProfile = $env:USERPROFILE
        $process = $null
        try {
            New-Item -ItemType Directory -Path "$shortcutRoot\scripts", (Split-Path $receiptPath),
                $doomDirectory, "$compiler\bin", $taskbar, $desktop, "$programs\Emacs-30.2" -Force | Out-Null
            Copy-Item "$PSScriptRoot\install-emacs-shortcut.ps1", "$PSScriptRoot\emacs-windows.ps1",
                "$PSScriptRoot\emacs-desktop.ps1", "$PSScriptRoot\install-state.ps1" "$shortcutRoot\scripts"
            . "$shortcutRoot\scripts\emacs-desktop.ps1"
            New-Item -ItemType File -Path "$compiler\bin\libgccjit-0.dll", "$doomDirectory\early-init.el" | Out-Null
            New-Item -ItemType File -Path $desktopLauncher | Out-Null
            $env:USERPROFILE = $homeDirectory
            $shell = New-Object -ComObject WScript.Shell
            $shortcutPath = Join-Path $programs 'Doom Emacs.lnk'
            $pinnedPath = Join-Path $taskbar 'Doom Emacs.lnk'
            $pin = $shell.CreateShortcut($pinnedPath)
            $pin.TargetPath = $env:ComSpec
            $pin.Save()
            $renamedPinPath = Join-Path $taskbar 'Doom Emacs (2).lnk'
            $renamedPin = $shell.CreateShortcut($renamedPinPath)
            $renamedPin.TargetPath = $env:ComSpec
            $renamedPin.Save()
            [Dotfiles.EmacsDesktop]::SetShortcutAppId($renamedPinPath, 'Dotfiles.DoomEmacs')
            $unrelatedPinPath = Join-Path $taskbar 'Another editor.lnk'
            $unrelatedPin = $shell.CreateShortcut($unrelatedPinPath)
            $unrelatedPin.TargetPath = $env:ComSpec
            $unrelatedPin.Save()
            $unrelatedPinHash = (Get-FileHash -LiteralPath $unrelatedPinPath).Hash
            $legacyMenu = Join-Path $programs 'Emacs-30.2\Emacs.lnk'
            $legacyPin = Join-Path $taskbar 'emacs.lnk'
            $diagnostic = Join-Path $programs 'Emacs clean.lnk'
            $document = Join-Path $desktop 'Notes.lnk'
            foreach ($path in @($legacyMenu, $legacyPin, $diagnostic, $document)) {
                $link = $shell.CreateShortcut($path)
                $link.TargetPath = 'C:\legacy\Emacs\bin\runemacs.exe'
                if ($path -eq $diagnostic) { $link.Arguments = '-q' }
                if ($path -eq $document) { $link.Arguments = '"C:\notes -q folder\entry.org"' }
                $link.Save()
                [void][Runtime.InteropServices.Marshal]::FinalReleaseComObject($link)
            }
            $diagnosticHash = (Get-FileHash -LiteralPath $diagnostic).Hash
            New-Item -Path "$classes\.txt\OpenWithProgids" -Force | Out-Null
            Set-ItemProperty -LiteralPath "$classes\.txt" -Name '(Default)' -Value 'Existing.Text'
            Set-ItemProperty -LiteralPath "$classes\.txt\OpenWithProgids" -Name 'Existing.Editor' -Value ''
            . "$shortcutRoot\scripts\emacs-windows.ps1"
            foreach ($build in @('first build', 'replacement build')) {
                New-Item -ItemType Directory -Path "$shortcutRoot\$build\bin" -Force | Out-Null
                $iconDirectory = "$shortcutRoot\$build\share\icons\hicolor\scalable\apps"
                New-Item -ItemType Directory -Path $iconDirectory -Force | Out-Null
                New-Item -ItemType File -Path "$iconDirectory\emacs.ico" | Out-Null
                New-Item -ItemType File -Path "$shortcutRoot\$build\bin\emacs.exe", "$shortcutRoot\$build\bin\runemacs.exe",
                    "$shortcutRoot\$build\bin\emacsclient.exe", "$shortcutRoot\$build\bin\emacsclientw.exe" | Out-Null
                @{ executable = "$shortcutRoot\$build\bin\emacs.exe"; compilerRoot = $compiler } |
                    ConvertTo-Json | Set-Content -LiteralPath $receiptPath
                $fileIds = @{}
                foreach ($path in @($pinnedPath, $renamedPinPath, $legacyPin)) {
                    $fileIds[$path] = [Dotfiles.ShortcutFileIdentity]::Read($path)
                }
                & "$shortcutRoot\scripts\install-emacs-shortcut.ps1" @installArguments
                foreach ($path in $fileIds.Keys) {
                    Assert-True ([Dotfiles.ShortcutFileIdentity]::Read($path) -ceq $fileIds[$path]) `
                        'Shortcut reconciliation replaced a pinned file record, which makes Windows follow a deleted safe-save temporary file'
                }
                $shortcut = $shell.CreateShortcut($shortcutPath)
                $configuration = Get-DotfilesDoomClientConfiguration -DesktopLauncher $desktopLauncher
                Assert-True (-not (Test-Path -LiteralPath $legacyMenu)) 'Stock Emacs Start menu duplicate was not retired'
                Assert-True ((Get-FileHash -LiteralPath $diagnostic).Hash -eq $diagnosticHash) 'Explicit -q shortcut was changed'
                $documentLink = $shell.CreateShortcut($document)
                Assert-True ($documentLink.TargetPath -eq $desktopLauncher -and
                    $documentLink.Arguments -ceq (ConvertTo-DotfilesWindowsCommandLine ($configuration.DesktopArguments + @('C:\notes -q folder\entry.org')))) 'Migrated document shortcut lost its file or mistook an embedded -q for an option'
                Assert-True ($shortcut.TargetPath -eq $configuration.Target) 'Shortcut bypasses the selected client'
                Assert-True ($shortcut.Arguments -ceq (ConvertTo-DotfilesWindowsCommandLine $configuration.Arguments)) 'Shortcut lost the managed fallback or quoting'
                if ($configuration.NativeClient) {
                    Assert-True ($shortcut.TargetPath -eq $desktopLauncher -and
                        $configuration.Arguments.Count -eq 0) 'Desktop activation does not use a stable, argument-free native frontend'
                }
                Assert-True ($shortcut.WorkingDirectory -eq $homeDirectory) 'Shortcut starts in the installer directory'
                Assert-True ($shortcut.IconLocation -eq $configuration.IconResource) 'Shortcut did not use the installed Emacs icon'
                foreach ($path in @($shortcutPath, (Join-Path $sendTo 'Doom Emacs.lnk'), $pinnedPath, $renamedPinPath, $legacyPin)) {
                    Assert-True ($shell.CreateShortcut($path).TargetPath -eq $configuration.Target) 'Renamed managed pin did not follow the selected launcher'
                    Assert-True ([Dotfiles.EmacsDesktop]::GetShortcutAppId($path) -ceq $configuration.AppId) `
                        'Managed shortcuts and existing taskbar pin must share the frame application identity'
                    Assert-True (-not [Dotfiles.EmacsDesktop]::SetShortcutIdentity($path,
                        $configuration.AppId, $configuration.RelaunchCommand, $configuration.IconResource)) `
                        'Installer must reconcile shell icon and relaunch metadata as well as the application identity'
                }
                $pin = $shell.CreateShortcut($pinnedPath)
                Assert-True ($pin.TargetPath -eq $configuration.Target -and
                    $pin.IconLocation -eq $configuration.IconResource) 'Existing managed taskbar pin was not repaired'
                $sendShortcut = $shell.CreateShortcut((Join-Path $sendTo 'Doom Emacs.lnk'))
                Assert-True ($sendShortcut.TargetPath -eq $shortcut.TargetPath -and $sendShortcut.Arguments -eq $shortcut.Arguments) 'Send to does not use the same daemon client'
                Assert-True ((Get-Item -LiteralPath "$classes\.txt").GetValue('') -eq 'Existing.Text' -and
                    $null -ne (Get-Item -LiteralPath "$classes\.txt\OpenWithProgids").GetValue('Existing.Editor') -and
                    $null -ne (Get-Item -LiteralPath "$classes\.txt\OpenWithProgids").GetValue('Dotfiles.DoomEmacs')) 'Open with replaced existing file associations'
                $fileCommand = (Get-Item -LiteralPath "$classes\*\shell\OpenWithEmacs\command").GetValue('')
                Assert-True ($fileCommand.EndsWith('"%1"') -and $fileCommand.Contains($configuration.Target)) 'File action lost the client or file placeholder'
                $folderCommand = (Get-Item -LiteralPath "$classes\Directory\Background\shell\OpenInEmacs\command").GetValue('')
                Assert-True ($folderCommand.EndsWith('"%V\."')) 'Folder background does not preserve drive-root quoting'
                foreach ($name in @('emacs.exe', 'runemacs.exe', 'emacsclient.exe', 'emacsclientw.exe')) {
                    Assert-True ((Get-Item -LiteralPath "$classes\AppPaths\$name").GetValue('') -ceq
                        (Join-Path (Split-Path $desktopLauncher) $name)) 'Windows App Paths bypassed the stable native frontend'
                }
                $editor = (Get-Item -LiteralPath "$classes\Environment").GetValue('EDITOR')
                Assert-True ($editor -ceq (Get-Item -LiteralPath "$classes\Environment").GetValue('VISUAL') -and
                    $editor.Contains((Join-Path (Split-Path $desktopLauncher) 'emacsclient.exe'))) 'External editor environment bypassed approved client routing'
                $shortcutTime = (Get-Item -LiteralPath $shortcutPath).LastWriteTimeUtc
                $sendTime = (Get-Item -LiteralPath (Join-Path $sendTo 'Doom Emacs.lnk')).LastWriteTimeUtc
                $pinTime = (Get-Item -LiteralPath $pinnedPath).LastWriteTimeUtc
                $renamedPinTime = (Get-Item -LiteralPath $renamedPinPath).LastWriteTimeUtc
                $documentTime = (Get-Item -LiteralPath $document).LastWriteTimeUtc
                & "$shortcutRoot\scripts\install-emacs-shortcut.ps1" @installArguments
                Assert-True ((Get-Item -LiteralPath $shortcutPath).LastWriteTimeUtc -eq $shortcutTime -and
                    (Get-Item -LiteralPath (Join-Path $sendTo 'Doom Emacs.lnk')).LastWriteTimeUtc -eq $sendTime -and
                    (Get-Item -LiteralPath $pinnedPath).LastWriteTimeUtc -eq $pinTime -and
                    (Get-Item -LiteralPath $renamedPinPath).LastWriteTimeUtc -eq $renamedPinTime -and
                    (Get-Item -LiteralPath $document).LastWriteTimeUtc -eq $documentTime) `
                    'Unchanged desktop reconciliation rewrote existing shortcuts'
                Assert-True ((Get-FileHash -LiteralPath $unrelatedPinPath).Hash -eq $unrelatedPinHash) 'Desktop reconciliation changed an unrelated pin'
                $shortcut.Arguments = 'stale shortcut'
                $shortcut.Save()
            }
            foreach ($missing in @($receiptPath, "$doomDirectory\early-init.el", "$shortcutRoot\replacement build\bin\emacsclientw.exe")) {
                $beforeShortcut = (Get-FileHash -LiteralPath $shortcutPath).Hash
                Move-Item -LiteralPath $missing -Destination "$missing.saved"
                try {
                    $failure = $null
                    try { & "$shortcutRoot\scripts\install-emacs-shortcut.ps1" @installArguments }
                    catch { $failure = $_ }
                    Assert-True ($null -ne $failure) "Shortcut ignored missing prerequisite: $missing"
                    Assert-True ((Get-FileHash -LiteralPath $shortcutPath).Hash -eq $beforeShortcut) 'Failed setup changed the existing shortcut'
                } finally { Move-Item -LiteralPath "$missing.saved" -Destination $missing }
            }
            & {
                function New-Object {
                    param($ComObject)
                    Assert-True ($ComObject -eq 'Scripting.FileSystemObject') 'Unexpected COM dependency'
                    $filesystem = [pscustomobject]@{}
                    $filesystem | Add-Member ScriptMethod GetFile {
                        param($Path)
                        [pscustomobject]@{ ShortPath = $Path }
                    }
                    return $filesystem
                }
                $configuration = Get-DotfilesDoomClientConfiguration -DesktopLauncher $desktopLauncher
                Assert-True ($configuration.NativeClient -and
                    $configuration.Target -eq $desktopLauncher -and
                    $configuration.Arguments.Count -eq 0) 'Unavailable short paths changed native activation or reintroduced nested bootstrap arguments'
            }
            $argumentProbe = Join-Path $shortcutRoot 'quote probe.ps1'
            $argumentResult = Join-Path $shortcutRoot 'quote result.json'
            Set-Content -LiteralPath $argumentProbe @'
param([string]$Result)
ConvertTo-Json -InputObject @($args) -Compress | Set-Content -LiteralPath $Result
'@
            $expected = @('C:\space path\', 'say "hi"', '', 'C:\name&other\file.txt')
            $start = [Diagnostics.ProcessStartInfo]::new((Join-Path $PSHOME 'pwsh.exe'))
            $start.UseShellExecute = $false
            $start.Arguments = ConvertTo-DotfilesWindowsCommandLine (@('-NoProfile', '-File', $argumentProbe, '-Result', $argumentResult) + $expected)
            $process = [Diagnostics.Process]::Start($start)
            $process.WaitForExit()
            $actual = @(Get-Content -LiteralPath $argumentResult -Raw | ConvertFrom-Json)
            Assert-True ($process.ExitCode -eq 0 -and $actual.Count -eq $expected.Count -and
                -not (Compare-Object $actual $expected -CaseSensitive)) 'Windows command-line quoting changed arguments'
            Write-Host 'PASS: native client shortcuts, Send to, non-destructive Open with, folder actions and Windows argument quoting'
        } finally {
            if ($process) { $process.Dispose() }
            $env:USERPROFILE = $previousProfile
            if (Test-Path -LiteralPath $classes) { Remove-Item -LiteralPath $classes -Recurse -Force }
        }
    }
    & {
        . "$fixture\scripts\build-emacs-windows.ps1"
        $programs = Join-Path $fixture 'acceptance Programs'
        $marker = Join-Path $fixture 'scripts\shortcut-refreshed'
        New-Item -ItemType Directory -Path $programs -Force | Out-Null
        Set-Content -LiteralPath "$fixture\scripts\install-emacs-shortcut.ps1" @'
Set-Content -LiteralPath (Join-Path $PSScriptRoot 'shortcut-refreshed') -Value 'refreshed'
'@
        Update-EmacsShellIntegration -ProgramsDirectory $programs
        Assert-True (-not (Test-Path -LiteralPath $marker)) 'Building Emacs created an unsolicited desktop integration'
        New-Item -ItemType File -Path (Join-Path $programs 'Doom Emacs.lnk') | Out-Null
        Update-EmacsShellIntegration -ProgramsDirectory $programs
        Assert-True (Test-Path -LiteralPath $marker) 'Accepting a later build did not refresh installed native-client entries'
        Write-Host 'PASS: accepted-build refresh preserves native shortcut selection without unsolicited setup'
    }
    & {
        $profilePath = Join-Path $PSScriptRoot '..\config\shell\doom.ps1'
        $ast = [Management.Automation.Language.Parser]::ParseFile($profilePath, [ref]$null, [ref]$null)
        foreach ($name in @('emacs', 'runemacs', 'emacsclient', 'emacsclientw')) {
            $function = $ast.Find({ param($node) $node -is [Management.Automation.Language.FunctionDefinitionAst] -and $node.Name -eq $name }, $true)
            . ([scriptblock]::Create($function.Extent.Text))
        }
        $script:DotfilesEmacsBin = 'native frontend directory'
        function Join-Path { param($Path, $ChildPath) $ChildPath }
        function emacs.exe { $script:profileLaunch = @{ Name = 'emacs'; Arguments = @($args) } }
        function runemacs.exe { $script:profileLaunch = @{ Name = 'runemacs'; Arguments = @($args) } }
        function emacsclient.exe { $script:profileLaunch = @{ Name = 'emacsclient'; Arguments = @($args) } }
        function emacsclientw.exe { $script:profileLaunch = @{ Name = 'emacsclientw'; Arguments = @($args) } }
        emacs 'a file.txt' '.'
        Assert-True ($script:profileLaunch.Name -ceq 'emacs' -and
            ($script:profileLaunch.Arguments -join '|') -eq 'a file.txt|.') 'Plain shell opens bypass the daemon'
        emacs '--batch' '--version'
        Assert-True ($script:profileLaunch.Name -ceq 'emacs' -and
            ($script:profileLaunch.Arguments -join '|') -eq '--batch|--version') 'Explicit editor flags lost direct invocation'
        foreach ($option in @('-q', '-Q')) {
            emacs $option
            Assert-True ($script:profileLaunch.Name -ceq 'emacs' -and $script:profileLaunch.Arguments[0] -ceq $option) 'Shell no-init launch was not forwarded unchanged'
            runemacs $option
            Assert-True ($script:profileLaunch.Name -ceq 'runemacs' -and $script:profileLaunch.Arguments[0] -ceq $option) 'GUI shell entry bypassed managed diagnostic dispatch'
        }
        emacsclient -e '(emacs-pid)'
        Assert-True ($script:profileLaunch.Name -ceq 'emacsclient' -and $script:profileLaunch.Arguments[0] -ceq '-e') 'Console evaluation bypassed shared native routing'
        Write-Host 'PASS: PowerShell file opens reuse the daemon while explicit editor flags are preserved'
    }
} finally {
    [GC]::Collect()
    [GC]::WaitForPendingFinalizers()
    Remove-Item -LiteralPath $fixture -Recurse -Force
    $global:LASTEXITCODE = $originalExit
}
