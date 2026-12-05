# Offline policy tests: all package-manager calls and tool discovery are mocked.
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\windows-architecture.ps1"
. "$PSScriptRoot\install-state.ps1"
$root = $PSScriptRoot
$originalPath = $env:PATH
$originalExit = $global:LASTEXITCODE
$originalProgramFiles = $env:ProgramFiles
if (-not $env:ProgramFiles) { $env:ProgramFiles = [IO.Path]::GetTempPath() }

function Assert-True($condition, $message) {
    if (-not $condition) { throw $message }
}

try {
    foreach ($case in @(
        'python-existing', 'python-missing', 'python-broken', 'python-download-fails',
        'python-pinned-install', 'python-default-install', 'python-invalid-version',
        'python-ruff-uv-only', 'gnuplot-existing', 'gnuplot-broken', 'gnuplot-no-elevation',
        'gnuplot-cancelled', 'gnuplot-pinned-install', 'gnuplot-catalog-install', 'gnuplot-repeat-install'
    )) {
        $global:DotfilesPolicyCase = $case
        $global:DotfilesPolicyCalls = @()
        $global:DotfilesPolicyInstalled = $case -in @('python-existing', 'python-broken', 'gnuplot-existing', 'gnuplot-broken')
        $expectedFailure = $case -in @(
            'python-missing', 'python-broken', 'python-download-fails', 'python-invalid-version',
            'python-ruff-uv-only', 'gnuplot-no-elevation', 'gnuplot-cancelled', 'gnuplot-broken'
        )
        & {
            function pyright {
                $global:LASTEXITCODE = if ($global:DotfilesPolicyCase -eq 'python-broken') { 1 } else { 0 }
                'pyright 1.1.414'
            }
            function ruff { $global:LASTEXITCODE = 0; 'ruff 0.16.7' }
            function gnuplot {
                $global:LASTEXITCODE = if ($global:DotfilesPolicyCase -eq 'gnuplot-broken') { 1 } else { 0 }
                'gnuplot 6.0 patchlevel 4'
            }
            function Get-Command($Name, $ErrorAction, $CommandType) {
                if ($global:DotfilesPolicyInstalled -or
                    ($Name -eq 'ruff' -and $global:DotfilesPolicyCase -in @('python-download-fails', 'python-pinned-install', 'python-default-install', 'python-invalid-version')) -or
                    ($Name -eq 'pyright' -and $global:DotfilesPolicyCase -eq 'python-ruff-uv-only')) {
                    Microsoft.PowerShell.Core\Get-Command $Name -CommandType Function
                }
            }
            function Test-Path { $false } # Never write the real user PATH.
            function uv { throw 'Pyright must not use the Python wrapper.' }
            function npm {
                $global:DotfilesPolicyCalls += ,@($args)
                $global:LASTEXITCODE = if ($global:DotfilesPolicyCase -eq 'python-download-fails') { 1 } else { 0 }
            }
            function winget {
                $global:DotfilesPolicyCalls += ,@($args)
                $global:LASTEXITCODE = if ($global:DotfilesPolicyCase -eq 'gnuplot-cancelled') { 2 } else { 0 }
                if ($global:DotfilesPolicyCase -eq 'gnuplot-repeat-install') {
                    Set-Variable -Name DotfilesPolicyInstalled -Scope Global -Value $true
                }
            }

            $failure = $null
            try {
                if ($case -like 'python-*') {
                    if ($case -in @('python-download-fails', 'python-pinned-install')) {
                        & (Join-Path $root 'install-python-tools.ps1') -AllowPyrightDownloads `
                            -PyrightVersion '1.1.414' -RuffVersion '0.16.7'
                    } elseif ($case -eq 'python-default-install') {
                        & (Join-Path $root 'install-python-tools.ps1') -AllowPyrightDownloads
                    } elseif ($case -eq 'python-invalid-version') {
                        & (Join-Path $root 'install-python-tools.ps1') -AllowPyrightDownloads -PyrightVersion latest
                    } elseif ($case -eq 'python-ruff-uv-only') {
                        & (Join-Path $root 'install-python-tools.ps1') -AllowUvDownloads -RuffVersion '0.17.3'
                    } else {
                        & (Join-Path $root 'install-python-tools.ps1')
                    }
                } else {
                    $options = @{ AllowElevation = $case -in @('gnuplot-cancelled', 'gnuplot-pinned-install', 'gnuplot-catalog-install', 'gnuplot-repeat-install') }
                    if ($case -notin @('gnuplot-catalog-install', 'gnuplot-repeat-install')) { $options.Version = '6.0 patchlevel 4' }
                    & (Join-Path $root 'install-gnuplot.ps1') @options
                    if ($case -eq 'gnuplot-repeat-install') {
                        & (Join-Path $root 'install-gnuplot.ps1') @options
                    }
                }
            } catch {
                $failure = $_
            }
            Assert-True (($null -ne $failure) -eq $expectedFailure) `
                "Unexpected result for $case : $failure"
            $expectedCalls = switch ($case) {
                'python-download-fails' { 1 }
                'python-pinned-install' { 1 }
                'python-default-install' { 1 }
                'gnuplot-cancelled' { 1 }
                'gnuplot-pinned-install' { 1 }
                'gnuplot-catalog-install' { 1 }
                'gnuplot-repeat-install' { 1 }
                default { 0 }
            }
            Assert-True ($global:DotfilesPolicyCalls.Count -eq $expectedCalls) "Unexpected package-manager calls: $case"
            foreach ($call in $global:DotfilesPolicyCalls) {
                if ($case -like 'python-*') {
                    $expected = if ($case -eq 'python-default-install') { 'pyright' } else { 'pyright@1.1.414' }
                    Assert-True (($call -join ' ') -ceq "install --global $expected") `
                        'Pyright must use npm global installation with an optional exact version and no registry override'
                } else {
                    foreach ($arg in @('--no-upgrade', '--scope', 'machine', '--source', 'winget')) {
                        Assert-True ($call -contains $arg) "Missing WinGet safeguard: $arg"
                    }
                    if ($case -in @('gnuplot-catalog-install', 'gnuplot-repeat-install')) {
                        Assert-True ($call -notcontains '--version') 'Default Gnuplot install must use catalog release selection'
                    } else {
                        Assert-True ($call[$call.IndexOf('--version') + 1] -eq '6.0 patchlevel 4') 'Gnuplot override was not forwarded'
                    }
                }
            }
        }
        Write-Host "PASS: $case"
    }

    foreach ($scriptPath in @(
        [IO.Path]::Combine($root, '..', 'install.ps1'),
        [IO.Path]::Combine($root, 'install-prerequisites.ps1'),
        [IO.Path]::Combine($root, 'windows-architecture.ps1'),
        [IO.Path]::Combine($root, 'install-roslyn-lsp.ps1'),
        [IO.Path]::Combine($root, 'install-python-tools.ps1'),
        [IO.Path]::Combine($root, 'install-ruff-windows.ps1'),
        [IO.Path]::Combine($root, 'install-gnuplot.ps1'),
        [IO.Path]::Combine($root, 'doctor.ps1'),
        [IO.Path]::Combine($root, 'setup-doom.ps1'),
        [IO.Path]::Combine($root, 'emacs-paths.ps1'),
        [IO.Path]::Combine($root, 'invoke-doom.ps1')
    )) {
        $tokens = $null
        $errors = $null
        $ast = [System.Management.Automation.Language.Parser]::ParseFile(
            $scriptPath, [ref]$tokens, [ref]$errors)
        Assert-True ($errors.Count -eq 0) "Parse errors in $scriptPath : $errors"
        if ($scriptPath -like '*install-prerequisites.ps1' -or
            $scriptPath -like '*doctor.ps1') {
            Assert-True ($ast.Extent.Text -notmatch 'bash-language-server') `
                "Windows provisioning must not require or reinstall Bash language server: $scriptPath"
        }
        if ($scriptPath -like '*doctor.ps1') {
            Assert-True ($ast.Extent.Text -notmatch 'uv\s+tool\s+install\s+--force\s+(pyright|ruff)') `
                'Doctor must not force unpinned Pyright or Ruff downloads'
            Assert-True ($ast.Extent.Text -match 'install-python-tools\.ps1') `
                'Doctor must direct Python tool remediation through the policy helper'
            & {
                $testTool = $ast.Find({
                    param($node)
                    $node -is [System.Management.Automation.Language.FunctionDefinitionAst] -and
                    $node.Name -eq 'Test-Tool'
                }, $true)
                . ([scriptblock]::Create($testTool.Extent.Text))
                function Get-Command { [pscustomobject]@{ Source = 'fixture' } }
                function dotnet { $global:LASTEXITCODE = 0; "$sdk [C:\dotnet\sdk]" }
                function Get-ToolVersion {}
                $Quiet = $true
                foreach ($sdk in @('9.0.321', '10.0.100-preview.1', '10.0.404')) {
                    $script:passed = 0
                    $script:failed = 0
                    $script:missingTools = @()
                    $result = Test-Tool @{ Name = 'dotnet-sdk-10'; Fix = 'fixture' }
                    Assert-True ($result -eq ($sdk -eq '10.0.404')) `
                        'Doctor must require the stable baseline SDK, not merely a working dotnet command.'
                }
                Write-Host 'PASS: doctor rejects legacy and preview SDKs for the stable SDK baseline'
            }
            & {
                $fontCheck = $ast.Find({
                    param($node)
                    $node -is [System.Management.Automation.Language.FunctionDefinitionAst] -and
                    $node.Name -eq 'Test-RequiredFonts'
                }, $true)
                . ([scriptblock]::Create($fontCheck.Extent.Text))
                function Get-DotfilesFontFamily { $availableFonts }
                $Quiet = $true
                foreach ($case in @(
                    @{ Fonts = @('Inter', 'Symbols Nerd Font Mono', 'JetBrainsMono NF', 'Cascadia Code NF'); Fails = 0 },
                    @{ Fonts = @('Inter', 'Symbols Nerd Font Mono', 'JetBrainsMono Nerd Font', 'Cascadia Code NF'); Fails = 0 },
                    @{ Fonts = @('Inter', 'JetBrainsMono NF', 'Cascadia Code NF'); Fails = 1 },
                    @{ Fonts = @('Symbols Nerd Font Mono', 'JetBrainsMono NF', 'Cascadia Code NF'); Fails = 1 },
                    @{ Fonts = @('Inter', 'Symbols Nerd Font Mono', 'Cascadia Code NF'); Fails = 1 },
                    @{ Fonts = @('Inter', 'Symbols Nerd Font Mono', 'JetBrainsMono NF', 'CaskaydiaCove NF'); Fails = 1 },
                    @{ Fonts = @(); Fails = 4 }
                )) {
                    $availableFonts = $case.Fonts
                    $script:passed = 0
                    $script:failed = 0
                    Test-RequiredFonts
                    Assert-True ($script:failed -eq $case.Fails -and $script:passed -eq (4 - $case.Fails)) `
                        'Doctor must fail for missing baseline font families, accepting Windows Nerd Font aliases.'
                }
                Write-Host 'PASS: doctor detects missing UI, icon, coding, and exact Terminal fonts rather than trusting downloaded files'
            }
            $definition = $ast.Find({
                param($node)
                $node -is [System.Management.Automation.Language.FunctionDefinitionAst] -and
                $node.Name -eq 'Test-DefenderExclusions'
            }, $true)
            Assert-True ($null -ne $definition) 'Defender advisory function not found'
            foreach ($case in @('covered', 'missing', 'unavailable', 'covered-quiet', 'missing-quiet', 'unavailable-quiet', 'missing-quoted')) {
                & {
                    $kind = $case -replace '-(?:quiet|quoted)$', ''
                    $Quiet = $case.EndsWith('-quiet')
                    $messages = [Collections.Generic.List[string]]::new()
                    $fixtureRoot = if ($case.EndsWith('-quoted')) { "C:\Test O'Brien\dotfiles\scripts" } else { $root }
                    $advisorySource = $definition.Extent.Text.Replace(
                        '$PSScriptRoot', "'$($fixtureRoot.Replace("'", "''"))'")
                    . ([scriptblock]::Create($advisorySource))
                    function Get-MpPreference {
                        if ($kind -eq 'unavailable') { throw 'Policy prevents querying exclusions' }
                        @{ ExclusionPath = if ($kind -eq 'covered') { @('C:\') } else { @() } }
                    }
                    function Test-Path { $true }
                    function Get-DotfilesEmacsPaths { 'C:\Test\Emacs' }
                    function Write-Host {
                        param($Object, $ForegroundColor)
                        $messages.Add([string]$Object)
                    }
                    function Write-Warning {
                        param($Message)
                        $messages.Add([string]$Message)
                    }
                    $script:passed = 0
                    $script:failed = 0
                    $script:advisories = 0
                    Test-DefenderExclusions
                    Assert-True ($script:passed -eq 0 -and $script:failed -eq 0) `
                        'Exclusion status must not count as a health pass or failure'
                    $expectedAdvisories = if ($kind -eq 'covered') { 0 } else { 1 }
                    Assert-True ($script:advisories -eq $expectedAdvisories) 'Missing Defender advisory'
                    $output = $messages -join "`n"
                    if ($kind -eq 'covered') {
                        Assert-True ($output -notmatch 'AddDefenderExclusions') 'Covered paths must not suggest changing exclusions'
                    } else {
                        Assert-True ($output -match 'PowerShell 7 as Administrator') 'Missing elevated-shell instructions'
                        Assert-True ($output.Contains('(Get-MpPreference -ErrorAction Stop).ExclusionPath')) 'Missing read-only inspection command'
                        $setupScript = (Join-Path $fixtureRoot 'setup-doom.ps1').Replace("'", "''")
                        Assert-True ($output.Contains("& '$setupScript' -AddDefenderExclusions")) 'Missing copy-pasteable exclusions-only command'
                        Assert-True ($output.Contains('Then rerun: sys check')) 'Missing post-change verification command'
                        Assert-True ($output -match 'even from administrators.*ask IT') 'Missing managed-policy guidance'
                        Assert-True ($output.Contains('C:\Test\Emacs')) 'Missing affected paths'
                    }
                }
                Write-Host "PASS: Defender guidance $case"
            }
        }
        if ($scriptPath -like '*invoke-doom.ps1') {
            $promptAssignment = $ast.Find({
                param($node)
                $node -is [System.Management.Automation.Language.AssignmentStatementAst] -and
                $node.Left.Extent.Text -eq '$suppressPrompts'
            }, $true)
            Assert-True ($null -ne $promptAssignment) 'Doom unattended prompt handling not found'
            foreach ($case in @(
                @{ Command = 'upgrade'; Force = $false; Redirected = $true; Expected = $true },
                @{ Command = 'upgrade'; Force = $false; Redirected = $false; Expected = $false },
                @{ Command = 'sync'; Force = $false; Redirected = $true; Expected = $false },
                @{ Command = 'doctor'; Force = $false; Redirected = $true; Expected = $false },
                @{ Command = 'sync'; Force = $true; Redirected = $false; Expected = $true }
            )) {
                $expression = $promptAssignment.Right.Extent.Text.
                    Replace('$Force', '$case.Force').Replace('$Command', '$case.Command').
                    Replace('[Console]::IsInputRedirected', '$case.Redirected')
                Assert-True ((& ([scriptblock]::Create($expression))) -eq $case.Expected) `
                    "Incorrect Doom prompt policy for $($case.Command), redirected=$($case.Redirected), force=$($case.Force)"
            }
            Write-Host 'PASS: unattended upgrades suppress prompts without changing interactive or other command defaults'
            $pipeAssignment = $ast.Find({
                param($node)
                $node -is [System.Management.Automation.Language.AssignmentStatementAst] -and
                $node.Left.Extent.Text -eq '$env:__DOOMPIPE'
            }, $true)
            Assert-True ($null -ne $pipeAssignment) 'Doom pipe detection not found'
            foreach ($case in @(
                @{ InputRedirected = $false; OutputRedirected = $false; Expected = '' },
                @{ InputRedirected = $false; OutputRedirected = $true; Expected = '1' },
                @{ InputRedirected = $true; OutputRedirected = $false; Expected = '0' },
                @{ InputRedirected = $true; OutputRedirected = $true; Expected = '01' }
            )) {
                # Inject console facts, retaining the launcher's pipe-detection logic.
                $expression = $pipeAssignment.Right.Extent.Text.
                    Replace('[Console]::IsInputRedirected', '$case.InputRedirected').
                    Replace('[Console]::IsOutputRedirected', '$case.OutputRedirected')
                $pipes = & ([scriptblock]::Create($expression))
                Assert-True ([string]$pipes -ceq $case.Expected) `
                    "Incorrect Doom pipes for input=$($case.InputRedirected), output=$($case.OutputRedirected): '$pipes'"
            }
            $upgrade = $ast.Find({
                param($node)
                $node -is [System.Management.Automation.Language.IfStatementAst] -and
                $node.Extent.Text.StartsWith('if ($Command -eq ''upgrade''')
            }, $true)
            Assert-True ($null -ne $upgrade) 'Explicit Doom upgrade flow not found'
            foreach ($case in @(
                @{ Name = 'unchanged'; Runs = 2; Calls = 'upgrade|upgrade -p|upgrade|upgrade -p' },
                @{ Name = 'core-update'; Runs = 2; Calls = 'upgrade|upgrade|upgrade -p' },
                @{ Name = 'detached'; Runs = 2; Calls = 'upgrade -p|upgrade -p' },
                @{ Name = 'dirty'; Runs = 1; Calls = ''; Fails = $true },
                @{ Name = 'dirty-with-args'; Runs = 1; Calls = ''; Fails = $true; Arguments = @('-p') },
                @{ Name = 'package-args'; Runs = 1; Calls = 'upgrade -p'; Arguments = @('-p') },
                @{ Name = 'git-error'; Runs = 1; Calls = ''; Fails = $true },
                @{ Name = 'upgrade-error'; Runs = 1; Calls = 'upgrade'; Fails = $true },
                @{ Name = 'package-error'; Runs = 1; Calls = 'upgrade|upgrade -p'; Fails = $true }
            )) {
                & {
                    $state = @{ Revision = 'before'; Calls = [Collections.Generic.List[string]]::new() }
                    function git {
                        $global:LASTEXITCODE = 0
                        if ($args -contains 'status') {
                            if ($case.Name -like 'dirty*') { ' M bin/doom' }
                            if ($case.Name -eq 'git-error') { $global:LASTEXITCODE = 128 }
                        } elseif ($args -contains 'symbolic-ref') {
                            if ($case.Name -eq 'detached') { $global:LASTEXITCODE = 1 } else { 'master' }
                        } elseif ($args -contains 'rev-parse') {
                            $state.Revision
                        } else { throw "Unexpected Git operation: $args" }
                    }
                    function doom {
                        $state.Calls.Add(($args -join ' '))
                        if ($case.Name -eq 'upgrade-error' -or
                            ($case.Name -eq 'package-error' -and $args -contains '-p')) {
                            throw 'Fixture update failure'
                        }
                        if ($case.Name -eq 'core-update') { $state.Revision = 'after' }
                    }
                    $Command = 'upgrade'
                    $doomArguments = @()
                    if ($case.Arguments) { $doomArguments = @($case.Arguments) }
                    $DoomDirectory = 'C:\DoomFixture'
                    $failure = $null
                    try {
                        foreach ($run in 1..$case.Runs) { & ([scriptblock]::Create($upgrade.Extent.Text)) }
                    } catch { $failure = $_ }
                    Assert-True (($null -ne $failure) -eq [bool]$case.Fails) `
                        "Unexpected explicit Doom upgrade result for $($case.Name): $failure"
                    if ($case.Fails) {
                        Assert-True ($failure.ToString() -match 'refusing to discard|Could not inspect Doom source|Fixture update failure') `
                            "Unexpected Doom failure: $failure"
                    }
                    Assert-True (($state.Calls -join '|') -ceq $case.Calls) `
                        "Wrong explicit Doom update sequence for $($case.Name): $($state.Calls -join '|')"
                }
                Write-Host "PASS: explicit Doom upgrades $($case.Name)"
            }
        }
        if ($scriptPath -like '*setup-doom.ps1') {
            Assert-True ($ast.Extent.Text -notmatch 'Add-Content') 'Setup must not append to the public config'
            $syncStart = $ast.EndBlock.Statements | Where-Object { $_.Extent.Text.StartsWith('$doomLocal =') }
            $syncEnd = $ast.EndBlock.Statements | Where-Object { $_.Extent.Text.StartsWith('$plantumlSource =') }
            $syncSource = ($ast.EndBlock.Statements | Where-Object {
                $_.Extent.StartOffset -ge $syncStart.Extent.StartOffset -and
                $_.Extent.StartOffset -lt $syncEnd.Extent.StartOffset
            } | ForEach-Object { $_.Extent.Text }) -join "`n"
            $setupCommand = $ast.Find({
                param($node)
                $node -is [System.Management.Automation.Language.FunctionDefinitionAst] -and
                $node.Name -eq 'Invoke-DoomSetupCommand'
            }, $true)
            foreach ($case in @('unchanged', 'config', 'packages', 'core', 'missing-output', 'corrupt-output', 'sync-failure')) {
                & {
                    $temporary = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-doom-sync-$([guid]::NewGuid().ToString('N'))"
                    $previousHome = $env:HOME
                    $previousLocal = $env:LOCALAPPDATA
                    $fixtureState = @{ Revision = 'before'; Fails = $false; Calls = [Collections.Generic.List[string]]::new() }
                    function git {
                        $global:LASTEXITCODE = 0
                        Assert-True ($args -contains 'rev-parse') 'Install must not fetch or upgrade Doom'
                        $fixtureState.Revision
                    }
                    function Test-DoomSetupInvoker {
                        param([string]$Command, [string]$DoomDirectory, [string]$EmacsExecutable, [switch]$Force)
                        Assert-True ($DoomDirectory -eq $doomDir -and $Force -and -not $EmacsExecutable) `
                            'Doom setup must use the runtime-selecting wrapper with its expected arguments'
                        Assert-True ($Command -in @('install', 'sync') -and $args.Count -eq 0) `
                            'Installation must never request Doom upgrades, unpinning or forced rebuilds'
                        $fixtureState.Calls.Add($Command)
                        if ($fixtureState.Fails) { throw 'Fixture sync failure' }
                        [void][IO.Directory]::CreateDirectory((Split-Path $generated -Parent))
                        [void][IO.Directory]::CreateDirectory((Join-Path $doomDir '.local\straight\repos'))
                        [IO.File]::WriteAllText($generated, 'generated profile')
                    }
                    try {
                        $env:HOME = $temporary
                        $env:LOCALAPPDATA = $temporary
                        $doomDir = Join-Path $temporary '.config\emacs'
                        $configDirectory = Join-Path $temporary '.config\doom'
                        [void][IO.Directory]::CreateDirectory($configDirectory)
                        [IO.File]::WriteAllText((Join-Path $configDirectory 'init.el'), 'initial')
                        [IO.File]::WriteAllText((Join-Path $configDirectory 'packages.el'), 'initial')
                        $generated = Join-Path $doomDir '.local\etc\@\init.d\05-doom.init.el'
                        $doomSetupInvoker = 'Test-DoomSetupInvoker'
                        $installStateHelper = Join-Path $root 'install-state.ps1'
                        $emacsExe = 'C:\EmacsFixture\emacs.exe'
                        . ([scriptblock]::Create($setupCommand.Extent.Text))
                        & ([scriptblock]::Create($syncSource))
                        $receipt = Join-Path $temporary 'dotfiles\install-state\doom-sync.json'
                        $saved = [IO.File]::ReadAllText($receipt)
                        switch ($case) {
                            'config' { [IO.File]::WriteAllText((Join-Path $configDirectory 'init.el'), 'changed') }
                            'packages' { [IO.File]::WriteAllText((Join-Path $configDirectory 'packages.el'), 'changed') }
                            'core' { $fixtureState.Revision = 'after' }
                            'missing-output' { Remove-Item -LiteralPath $generated }
                            'corrupt-output' { [IO.File]::WriteAllText($generated, 'corrupted') }
                            'sync-failure' {
                                [IO.File]::WriteAllText((Join-Path $configDirectory 'packages.el'), 'changed')
                                $fixtureState.Fails = $true
                            }
                        }
                        $failure = $null
                        try { & ([scriptblock]::Create($syncSource)) } catch { $failure = $_ }
                        Assert-True (($null -ne $failure) -eq ($case -eq 'sync-failure')) `
                            "Unexpected Doom reconciliation failure for ${case}: $failure"
                        if ($failure) {
                            Assert-True ($failure.ToString() -match 'Fixture sync failure' -and
                                [IO.File]::ReadAllText($receipt) -ceq $saved) 'Failed sync changed its success receipt'
                        }
                        $expected = if ($case -eq 'unchanged') { 'install|sync' } else { 'install|sync|sync' }
                        Assert-True (($fixtureState.Calls -join '|') -ceq $expected) `
                            "Wrong Doom reconciliation sequence for ${case}: $($fixtureState.Calls -join '|')"
                    } finally {
                        $env:HOME = $previousHome
                        $env:LOCALAPPDATA = $previousLocal
                        Remove-Item -LiteralPath $temporary -Recurse -Force
                    }
                }
                Write-Host "PASS: change-tracked Doom installation $case"
            }
            foreach ($exitCode in @(0, 1, 254)) {
                & {
                    function Test-Emacs {
                        $pipes = [string]$env:__DOOMPIPE
                        Assert-True ($pipes.Contains('0') -eq [Console]::IsInputRedirected) `
                            'Doom stdin redirection does not match the console'
                        Assert-True ($pipes.Contains('1') -eq [Console]::IsOutputRedirected) `
                            'Doom stdout redirection does not match the console'
                        $global:LASTEXITCODE = $exitCode
                    }
                    $emacsExe = 'Test-Emacs'
                    $doomSetupInvoker = Join-Path $root 'invoke-doom.ps1'
                    $doomDir = $root
                    $doomBin = $root
                    $previousStep = $env:__DOOMSTEP
                    $previousPipe = $env:__DOOMPIPE
                    $failed = $false
                    try { & $doomSetupInvoker -Command sync -DoomDirectory $doomDir -EmacsExecutable $emacsExe } catch { $failed = $true }
                    Assert-True ($failed -eq ($exitCode -ne 0)) "Lost Doom exit code $exitCode"
                    Assert-True ([string]$env:__DOOMSTEP -eq [string]$previousStep) 'Doom environment was not restored'
                    Assert-True ([string]$env:__DOOMPIPE -ceq [string]$previousPipe) 'Doom pipe state was not restored'
                }
            }
            foreach ($continuationExit in @(0, 5)) {
                & {
                    $temporary = Join-Path ([IO.Path]::GetTempPath()) ("dotfiles-doom-test-" + [guid]::NewGuid().ToString('N'))
                    New-Item -ItemType Directory -Path $temporary | Out-Null
                    $previousTemp = $env:TEMP
                    $previousStep = $env:__DOOMSTEP
                    $previousPath = $env:PATH
                    $global:DotfilesDoomCalls = 0
                    $global:DotfilesDoomExit = $continuationExit
                    function Test-Emacs {
                        $global:DotfilesDoomCalls++
                        if ($global:DotfilesDoomCalls -eq 1) {
                            $continuation = Join-Path $env:TEMP "doom.$($env:__DOOMPID).$($env:__DOOMSTEP).ps1"
                            Set-Content -LiteralPath $continuation -Value '$env:__DOOMSTEP = "1"; doom sync'
                            $global:LASTEXITCODE = 254
                        } else {
                            $global:LASTEXITCODE = $global:DotfilesDoomExit
                        }
                    }
                    try {
                        $env:TEMP = $temporary
                        $emacsExe = 'Test-Emacs'
                        $doomSetupInvoker = Join-Path $root 'invoke-doom.ps1'
                        $doomDir = $root
                        $failed = $false
                        try { & $doomSetupInvoker -Command sync -DoomDirectory $doomDir -EmacsExecutable $emacsExe } catch {
                            $failed = $true
                            Assert-True ($_.ToString() -match "exit $continuationExit") 'Continuation failure lost its exit code'
                        }
                        Assert-True ($global:DotfilesDoomCalls -eq 2) 'Doom continuation did not resume Emacs'
                        Assert-True ($failed -eq ($continuationExit -ne 0)) 'Incorrect Doom continuation result'
                        Assert-True ([string]$env:__DOOMSTEP -eq [string]$previousStep) 'Continuation context was not restored'
                        Assert-True ($env:PATH -eq $previousPath) 'Continuation PATH was not restored'
                    } finally {
                        $env:TEMP = $previousTemp
                        Remove-Item -LiteralPath $temporary -Recurse -Force
                        Remove-Variable DotfilesDoomCalls, DotfilesDoomExit -Scope Global
                    }
                }
            }
        }
        if ($scriptPath -like '*install-prerequisites.ps1') {
            $notifications = $ast.Find({
                param($node)
                $node -is [System.Management.Automation.Language.IfStatementAst] -and
                $node.Extent.Text.StartsWith('if (-not (Get-Module -ListAvailable BurntToast))')
            }, $true)
            Assert-True ($null -ne $notifications) 'BurntToast provisioning block not found'
            foreach ($case in @('existing', 'nuget', 'legacy', 'no-feed', 'untrusted', 'blocked', 'not-visible')) {
                & {
                    $script:burntToastInstalled = $case -eq 'existing'
                    $script:burntToastInstalls = 0
                    $script:burntToastQueries = 0
                    function Get-Module {
                        if ($script:burntToastInstalled) { [pscustomobject]@{ Name = 'BurntToast'; Version = '1.1.0' } }
                    }
                    function Get-Command {
                        if ($case -ne 'legacy') { [pscustomobject]@{ Name = 'Install-PSResource' } }
                    }
                    function Get-PSResourceRepository {
                        $script:burntToastQueries++
                        [pscustomobject]@{ Name = 'Containers'; ApiVersion = 'ContainerRegistry'; Priority = 0; Trusted = $true }
                        if ($case -ne 'no-feed') {
                            [pscustomobject]@{ Name = 'ApprovedModules'; ApiVersion = 'V3'; Priority = 2; Trusted = ($case -ne 'untrusted') }
                            [pscustomobject]@{ Name = 'PriorityModules'; ApiVersion = 'V2'; Priority = 1; Trusted = ($case -eq 'nuget') }
                        }
                    }
                    function Get-PSRepository {
                        $script:burntToastQueries++
                        [pscustomobject]@{ Name = 'ApprovedModules'; InstallationPolicy = 'Trusted' }
                        [pscustomobject]@{ Name = 'Untrusted'; InstallationPolicy = 'Untrusted' }
                    }
                    function Install-PSResource($Name, $Repository, $Scope, $ErrorAction, [switch]$TrustRepository) {
                        Assert-True ($Name -eq 'BurntToast' -and $Scope -eq 'CurrentUser') 'Unexpected module install'
                        $expectedRepositories = if ($case -eq 'nuget') { 'PriorityModules,ApprovedModules' } else { 'ApprovedModules' }
                        Assert-True (($Repository -join ',') -eq $expectedRepositories) 'Only trusted NuGet module feeds may be selected, in priority order'
                        Assert-True (-not $TrustRepository) 'Installer must not override repository trust'
                        Assert-True ($ErrorAction -eq 'Stop') 'Module download failures must be terminating'
                        $script:burntToastInstalls++
                        if ($case -eq 'blocked') { throw 'Simulated feed failure' }
                        $script:burntToastInstalled = $case -ne 'not-visible'
                    }
                    function Install-Module($Name, $Repository, $Scope, $ErrorAction, [switch]$Force) {
                        Assert-True (-not $Force) 'Legacy module install must not force a reinstall'
                        Install-PSResource -Name $Name -Repository $Repository -Scope $Scope -ErrorAction $ErrorAction
                    }
                    $failure = $null
                    try { . ([scriptblock]::Create($notifications.Extent.Text)) } catch { $failure = $_ }
                    Assert-True (($null -ne $failure) -eq ($case -in @('no-feed', 'untrusted', 'blocked', 'not-visible'))) `
                        "Unexpected BurntToast result for $case : $failure"
                    $expectedInstalls = if ($case -in @('existing', 'no-feed', 'untrusted')) { 0 } else { 1 }
                    Assert-True ($script:burntToastInstalls -eq $expectedInstalls) "Unexpected module downloads for $case"
                    if ($case -eq 'existing') {
                        Assert-True ($script:burntToastQueries -eq 0) 'Existing BurntToast must not query any feed'
                    }
                    if ($case -eq 'blocked') {
                        Assert-True ("$failure" -match 'Simulated feed failure') 'Feed errors must not be masked or retried'
                    }
                }
                Write-Host "PASS: BurntToast $case"
            }
            # Exercise the actual loop without executing the rest of the installer.
            $loop = $ast.Find({
                param($node)
                $node -is [System.Management.Automation.Language.ForEachStatementAst] -and
                $node.Variable.VariablePath.UserPath -eq 'pkg'
            }, $true)
            Assert-True ($null -ne $loop) 'WinGet loop not found'
            $packages = $ast.Find({
                param($node)
                $node -is [System.Management.Automation.Language.AssignmentStatementAst] -and
                $node.Left.Extent.Text -eq '$wingetPackages'
            }, $true)
            Assert-True ($null -ne $packages) 'WinGet package list not found'
            & {
                . ([scriptblock]::Create($packages.Extent.Text))
                $calls = [System.Collections.Generic.List[string]]::new()
                function Test-DotfilesPrerequisite($Id) {
                    if ($Id -eq 'Microsoft.DotNet.SDK.10') { return $calls.Contains($Id) }
                    return $true
                }
                function winget {
                    if ($args -match '^Python\.') {
                        throw 'Python provisioning belongs to the dedicated official-runtime bootstrap'
                    }
                    $id = $args[$args.IndexOf('--id') + 1]
                    $mode = if ($id -eq 'Microsoft.DotNet.SDK.10') { '--force' } else { '--no-upgrade' }
                    Assert-True ($args -contains $mode) 'An unusable SDK must reinstall despite stale registration; other packages must not force reinstall'
                    Assert-True ($args -contains '--architecture') 'WinGet must select an explicit architecture'
                    Assert-True ($args[$args.IndexOf('--architecture') + 1] -eq
                        (Get-DotfilesWingetArchitecture -Id $id -WarningAction SilentlyContinue)) `
                        "Incorrect WinGet architecture for $id"
                    $calls.Add($args[$args.IndexOf('--id') + 1])
                    $global:LASTEXITCODE = 0
                }
                & ([scriptblock]::Create($loop.Extent.Text))
                Assert-True ($calls -notcontains 'astral-sh.uv') 'uv belongs to the dedicated official-runtime bootstrap'
                Assert-True ($calls -notcontains 'UniversalCtags.Ctags') 'Ctags is optional, not a Windows prerequisite'
            }
            Assert-True ($ast.Extent.Text -match 'install-python-runtime\.ps1"\s+-AllowDownloads') `
                'Prerequisites must call the official Python/uv bootstrap'
            foreach ($exitCode in @(0, -1978335189, -1978335135, 2, 1)) {
                & {
                    $wingetPackages = @('example.package')
                    function winget { $global:LASTEXITCODE = $exitCode }
                    $failed = $false
                    try { & ([scriptblock]::Create($loop.Extent.Text)) } catch { $failed = $true }
                    Assert-True ($failed -eq ($exitCode -in @(1, 2))) "Incorrect WinGet handling for $exitCode"
                }
            }
        }
    }
    foreach ($forwardPath in @((Join-Path $root '..\install.ps1'), (Join-Path $root 'install-prerequisites.ps1'))) {
        $forwardAst = [System.Management.Automation.Language.Parser]::ParseFile($forwardPath, [ref]$tokens, [ref]$errors)
        $childName = if ([IO.Path]::GetFileName($forwardPath) -eq 'install.ps1') {
            'install-prerequisites.ps1'
        } else { 'install-python-tools.ps1' }
        $forwarder = $forwardAst.Find({
            param($node)
            $node -is [System.Management.Automation.Language.CommandAst] -and
            $node.CommandElements[0].Extent.Text.Contains($childName)
        }, $true)
        Assert-True ($null -ne $forwarder) "Installer forwarder missing: $childName"
        & {
            $scriptsDir = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-forward-$([guid]::NewGuid().ToString('N'))"
            [void][IO.Directory]::CreateDirectory($scriptsDir)
            try {
                [IO.File]::WriteAllText((Join-Path $scriptsDir $childName), @'
param([switch]$AllowPyrightDownloads, [string]$PyrightVersion, [switch]$AllowRuffDownloads,
      [string]$RuffVersion, [string]$GnuplotVersion, [switch]$AllowGnuplotElevation)
[pscustomobject]@{ DownloadPyright = [bool]$AllowPyrightDownloads; Pyright = $PyrightVersion;
                  Ruff = [bool]$AllowRuffDownloads; RuffVersion = $RuffVersion;
                  Gnuplot = [bool]$AllowGnuplotElevation; GnuplotVersion = $GnuplotVersion }
'@)
                $binding = [scriptblock]::Create($forwardAst.ParamBlock.Extent.Text + "`n" +
                    $forwarder.Extent.Text.Replace('$PSScriptRoot', '$scriptsDir'))
                if ([IO.Path]::GetFileName($forwardPath) -eq 'install.ps1') {
                    $result = & $binding
                    Assert-True ($result.DownloadPyright -and $result.Ruff -and $result.Gnuplot -and
                        -not $result.Pyright -and -not $result.GnuplotVersion) `
                        'Normal installation must enable baseline provisioning without requiring version arguments.'
                    $result = & $binding -AllowPyrightDownloads:$false -AllowRuffDownloads:$false -AllowGnuplotElevation:$false
                    Assert-True (-not $result.DownloadPyright -and -not $result.Ruff -and -not $result.Gnuplot) `
                        'Explicit download/elevation opt-outs must override installer defaults.'
                    $result = & $binding -AllowUvDownloads:$false
                    Assert-True (-not $result.DownloadPyright -and $result.Ruff -and $result.Gnuplot) `
                        'The legacy uv switch must retain its Pyright-only opt-out behavior.'
                }
                foreach ($pyrightConsent in @($false, $true)) {
                    $AllowPyrightDownloads = $pyrightConsent
                    $AllowRuffDownloads = -not $pyrightConsent
                    $PyrightVersion = '1.1.414'
                    $RuffVersion = '0.17.6'
                    $GnuplotVersion = $null
                    $AllowGnuplotElevation = $false
                    $result = & ([scriptblock]::Create($forwarder.Extent.Text.Replace('$PSScriptRoot', '$scriptsDir')))
                    Assert-True ($result.DownloadPyright -eq $pyrightConsent -and $result.Pyright -eq $PyrightVersion -and
                        $result.Ruff -eq (-not $pyrightConsent) -and $result.RuffVersion -eq $RuffVersion) `
                        'The single installer must forward exact pins and independent download consent.'
                }
            } finally { Remove-Item -LiteralPath $scriptsDir -Recurse -Force }
        }
        Write-Host "PASS: download consent and version forwarding to $childName"
    }
    & {
        $installAst = [System.Management.Automation.Language.Parser]::ParseFile(
            (Join-Path $root '..\install.ps1'), [ref]$tokens, [ref]$errors)
        Assert-True (-not $errors) 'The full installer must parse before testing its lifecycle.'
        $fixtureRoot = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-completion-$([guid]::NewGuid().ToString('N'))"
        $fixtureScripts = Join-Path $fixtureRoot 'scripts'
        [void][IO.Directory]::CreateDirectory($fixtureScripts)
        $state = @{ Calls = [Collections.Generic.List[string]]::new(); Case = ''; Complete = $false }
        function git { $global:LASTEXITCODE = 0; 'true' }
        function Write-Host {
            param($Object, $ForegroundColor)
            if ($Object -like '*Dotfiles installation complete!*') { $state.Complete = $true }
        }
        try {
            $names = $installAst.FindAll({
                param($node)
                $node -is [System.Management.Automation.Language.StringConstantExpressionAst] -and
                $node.Value -like '*.ps1' -and [IO.Path]::GetFileName($node.Value) -ceq $node.Value
            }, $true) | ForEach-Object Value | Sort-Object -Unique
            foreach ($name in $names) {
                [IO.File]::WriteAllText((Join-Path $fixtureScripts $name), @'
param([switch]$StartIfMissing)
$name = $MyInvocation.MyCommand.Name
$state.Calls.Add($name)
if ($name -eq 'restart-emacs-windows.ps1' -and -not $StartIfMissing) { throw 'Initial installation must support an absent daemon.' }
if ($name -eq 'install-emacs-taskbar.ps1') { throw 'Pinning belongs to the user, not the installer.' }
if (($state.Case -eq 'dependency-failure' -and $name -eq 'install-prerequisites.ps1') -or
    ($state.Case -eq 'restart-failure' -and $name -eq 'restart-emacs-windows.ps1')) { throw 'Expected lifecycle fixture failure.' }
'@)
            }
            $install = [scriptblock]::Create($installAst.Extent.Text.Replace('$PSScriptRoot', '$fixtureRoot'))
            foreach ($case in @('success', 'dependency-failure', 'restart-failure')) {
                $state.Calls.Clear(); $state.Case = $case; $state.Complete = $false
                $failure = $null
                try { & $install } catch { $failure = $_ }
                Assert-True (($null -eq $failure) -eq ($case -eq 'success')) "Unexpected install lifecycle result for ${case}: $failure"
                Assert-True ($state.Complete -eq ($case -eq 'success')) "Installation reported completion after $case"
                $restarts = @($state.Calls | Where-Object { $_ -eq 'restart-emacs-windows.ps1' }).Count
                $pins = @($state.Calls | Where-Object { $_ -eq 'install-emacs-taskbar.ps1' }).Count
                Assert-True ($restarts -eq [int]($case -ne 'dependency-failure')) "Restart ran after a dependency failure: $case"
                Assert-True ($pins -eq 0) "The installer attempted to change user pins: $case"
                if ($case -eq 'success') {
                    Assert-True ($state.Calls[$state.Calls.Count - 1] -ceq 'restart-emacs-windows.ps1') `
                        'Restart/client verification must be the final installation step.'
                }
            }
        } finally { Remove-Item -LiteralPath $fixtureRoot -Recurse -Force }
    }
    Write-Host 'PASS: full installer final restart/client, user-owned pinning, initial setup and failure propagation'
    & {
        $prerequisiteAst = [System.Management.Automation.Language.Parser]::ParseFile(
            (Join-Path $root 'install-prerequisites.ps1'), [ref]$tokens, [ref]$errors)
        $gnuplot = $prerequisiteAst.Find({
            param($node)
            $node -is [System.Management.Automation.Language.CommandAst] -and
            $node.CommandElements[0].Extent.Text.Contains('install-gnuplot.ps1')
        }, $true)
        $scriptsDir = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-gnuplot-forward-$([guid]::NewGuid().ToString('N'))"
        [void][IO.Directory]::CreateDirectory($scriptsDir)
        try {
            [IO.File]::WriteAllText((Join-Path $scriptsDir 'install-gnuplot.ps1'),
                'param([string]$Version, [switch]$AllowElevation); [pscustomobject]@{ Version = $Version; Elevation = [bool]$AllowElevation }')
            foreach ($AllowGnuplotElevation in @($false, $true)) {
                $GnuplotVersion = '6.0 patchlevel 4'
                $result = & ([scriptblock]::Create($gnuplot.Extent.Text.Replace('$PSScriptRoot', '$scriptsDir')))
                Assert-True ($result.Elevation -eq $AllowGnuplotElevation -and $result.Version -eq $GnuplotVersion) `
                    'Gnuplot must preserve the elevation opt-out and optional version override.'
            }
        } finally { Remove-Item -LiteralPath $scriptsDir -Recurse -Force }
        Write-Host 'PASS: Gnuplot elevation and version forwarding'
    }
    foreach ($missing in @($false, $true)) {
        & {
            $wingetPackages = @('example.present', 'example.missing')
            $packageCalls = [Collections.Generic.List[string]]::new()
            function Test-DotfilesPrerequisite($Id) { -not ($missing -and $Id -eq 'example.missing') }
            function winget { $packageCalls.Add(($args -join ' ')); $global:LASTEXITCODE = 0 }
            & ([scriptblock]::Create($loop.Extent.Text))
            Assert-True ($packageCalls.Count -eq [int]$missing) 'WinGet must only run for missing prerequisites.'
        }
    }
    Write-Host 'PASS: unchanged prerequisites do not invoke WinGet'

    foreach ($case in @('working-sdk', 'missing-sdk', 'incomplete-sdk')) {
        & {
            $wingetPackages = @('Microsoft.DotNet.SDK.10')
            $sdkState = @{ Present = $case -eq 'working-sdk'; Calls = 0 }
            function Test-DotfilesPrerequisite { $sdkState.Present }
            function winget {
                Assert-True ($args -contains '--force' -and $args -notcontains '--no-upgrade') `
                    'An absent native SDK must not be skipped because of stale bundle registration.'
                $sdkState.Calls++
                $sdkState.Present = $case -eq 'missing-sdk'
                $global:LASTEXITCODE = 0
            }
            $failure = $null
            try { & ([scriptblock]::Create($loop.Extent.Text)) } catch { $failure = $_ }
            Assert-True (($null -ne $failure) -eq ($case -eq 'incomplete-sdk')) `
                'WinGet success without a usable native SDK must fail installation.'
            Assert-True ($sdkState.Calls -eq [int]($case -ne 'working-sdk')) 'Working native SDKs must not be reinstalled.'
            Write-Host "PASS: SDK registration reconciliation $case"
        }
    }

    $bash = if ($IsWindows) {
        Join-Path (Split-Path (Split-Path (Get-Command git -ErrorAction Stop).Source)) 'bin\bash.exe'
    } else { (Get-Command bash -ErrorAction Stop).Source }
    $unixSource = [IO.File]::ReadAllText((Join-Path $root '..\install.sh'))
    $pythonSetup = [regex]::Match($unixSource, '(?s)# --- Python Tooling.*?(?=# --- Editor Setup ---)').Value
    Assert-True ([bool]$pythonSetup) 'Unix Python setup block not found'
    foreach ($case in @('existing', 'fresh', 'pinned', 'opt-out', 'ruff-opt-out', 'pyright-opt-out',
                        'broken', 'install-failure', 'ruff-install-failure', 'optional-skipped',
                        'pipenv-install-failure', 'nose-install-failure')) {
        $harness = @'
set -euo pipefail
fixture_case="$1"
ALLOW_UV_DOWNLOADS=true
ALLOW_PYRIGHT_DOWNLOADS=true
PYRIGHT_VERSION=''
RUFF_VERSION=''
[[ "$fixture_case" != opt-out ]] || ALLOW_UV_DOWNLOADS=false
[[ "$fixture_case" != opt-out && "$fixture_case" != pyright-opt-out ]] || ALLOW_PYRIGHT_DOWNLOADS=false
[[ "$fixture_case" != ruff-opt-out ]] || ALLOW_UV_DOWNLOADS=false
[[ "$fixture_case" != optional-skipped ]] || ALLOW_UV_DOWNLOADS=false
if [[ "$fixture_case" == pinned ]]; then
    PYRIGHT_VERSION=1.1.414
    RUFF_VERSION=0.17.6
fi
command() {
    if [[ "$1" == -v ]]; then
        case "$2" in
            pyright|ruff)
                [[ "$fixture_case" == existing || "$fixture_case" == broken ||
                   "$fixture_case" == optional-skipped || "$fixture_case" == pipenv-install-failure ||
                   "$fixture_case" == nose-install-failure ]]
                return ;;
            pipenv|nosetests) [[ "$fixture_case" == existing ]]; return ;;
        esac
    fi
    builtin command "$@"
}
brew() { [[ "$*" == 'install uv' ]]; }
pyright() { if [[ "$fixture_case" == broken ]]; then return 7; fi; echo 'pyright fixture'; }
ruff() { echo 'ruff fixture'; }
pipenv() { echo 'pipenv fixture'; }
nosetests() { echo 'nosetests fixture'; }
npm() {
    [[ "$1 $2" == 'install --global' ]] || return 99
    echo "npm:$3"
    if [[ "$fixture_case" == install-failure ]]; then return 9; fi
}
uv() {
    case "$1 $2" in
        'tool dir') echo /tmp/dotfiles-uv-fixture ;;
        'tool install')
            [[ "$3" == ruff || "$3" == ruff==* || "$3" == pipenv || "$3" == nose-py3 ]] || return 99
            echo "uv:$3"
            if [[ ( "$fixture_case" == ruff-install-failure && "$3" == ruff ) ||
                  ( "$fixture_case" == pipenv-install-failure && "$3" == pipenv ) ||
                  ( "$fixture_case" == nose-install-failure && "$3" == nose-py3 ) ]]; then
                return 9
            fi
            ;;
        'tool uninstall') ;;
        *) echo "Unexpected uv arguments: $*" >&2; return 99 ;;
    esac
}

'@
        $output = @(& $bash -c ($harness + "`n" + $pythonSetup) -- $case 2>&1)
        $expectedExit = switch -Wildcard ($case) { '*opt-out' { 1 }; 'broken' { 7 }; '*install-failure' { 9 }; default { 0 } }
        Assert-True ($LASTEXITCODE -eq $expectedExit) "Unix $case exit: $LASTEXITCODE : $output"
        $installs = @($output | Where-Object { "$_" -match '^(npm|uv):' })
        $expected = switch ($case) {
            'fresh' { 'npm:pyright'; 'uv:ruff'; 'uv:pipenv'; 'uv:nose-py3' }
            'pinned' { 'npm:pyright@1.1.414'; 'uv:ruff==0.17.6'; 'uv:pipenv'; 'uv:nose-py3' }
            'ruff-opt-out' { 'npm:pyright' }
            'install-failure' { 'npm:pyright' }
            'ruff-install-failure' { 'npm:pyright'; 'uv:ruff' }
            'pipenv-install-failure' { 'uv:pipenv' }
            'nose-install-failure' { 'uv:pipenv'; 'uv:nose-py3' }
        }
        Assert-True (($installs -join '|') -ceq ($expected -join '|')) "Unexpected Unix downloads for ${case}: $output"
        if ($case -eq 'optional-skipped') {
            Assert-True (@($output | Where-Object { "$_" -match '^Skipping optional (pipenv|nosetests)' }).Count -eq 2) `
                'The legacy download opt-out must skip both optional tools without failing existing editor tools.'
        }
        Write-Host "PASS: Unix Python tool provisioning $case"
    }
    $helpOutput = @(& $bash -c $unixSource -- --help 2>&1)
    Assert-True ($LASTEXITCODE -eq 0 -and ($helpOutput -join "`n") -match '--no-pyright-downloads') 'Unix installer help failed'
    $unixOptions = [regex]::Match($unixSource, '(?s)\A.*?(?=# --- Bootstrapper Mode ---)').Value
    Assert-True ([bool]$unixOptions) 'Unix installer option parser not found'
    foreach ($case in @(
        @{ Arguments = @(); Expected = 'true|true' },
        @{ Arguments = @('--no-pyright-downloads'); Expected = 'false|true' },
        @{ Arguments = @('--no-uv-downloads'); Expected = 'false|false' }
    )) {
        $arguments = $case.Arguments
        $output = @(& $bash -c ($unixOptions + "`n" + 'printf ''%s|%s'' "$ALLOW_PYRIGHT_DOWNLOADS" "$ALLOW_UV_DOWNLOADS"') -- @arguments 2>&1)
        Assert-True ($LASTEXITCODE -eq 0 -and ($output -join '') -ceq $case.Expected) `
            'Unix download flags must retain independent Pyright control and the legacy combined opt-out.'
    }
    foreach ($arguments in @(@('--pyright-version'), @('--ruff-version', 'latest'))) {
        $output = @(& $bash -c $unixSource -- @arguments 2>&1)
        Assert-True ($LASTEXITCODE -eq 2 -and ($output -join "`n") -match 'major.minor.patch') 'Invalid Unix version override was not rejected before installation'
    }
    Write-Host 'PASS: script parsing and WinGet exit handling'
} finally {
    $env:PATH = $originalPath
    if ($null -eq $originalProgramFiles) {
        Remove-Item Env:ProgramFiles -ErrorAction SilentlyContinue
    } else {
        $env:ProgramFiles = $originalProgramFiles
    }
    $global:LASTEXITCODE = $originalExit
    Remove-Variable DotfilesPolicyCase, DotfilesPolicyCalls, DotfilesPolicyInstalled -Scope Global
}
