# Offline change-tracking tests; all outputs and receipts stay in a temporary directory.
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\install-state.ps1"
$temporary = Join-Path ([IO.Path]::GetTempPath()) "dotfiles-state-$([guid]::NewGuid().ToString('N'))"
$previousExit = $global:LASTEXITCODE
try {
    [void][IO.Directory]::CreateDirectory($temporary)
    $sourceFile = Join-Path $temporary 'source.txt'
    $output = Join-Path $temporary 'built.txt'
    $stateDirectory = Join-Path $temporary 'state'
    [IO.File]::WriteAllText($sourceFile, 'first')
    $script:builds = 0
    $options = @{
        Name = 'fixture'; InputFiles = @($sourceFile); StateDirectory = $stateDirectory
        OutputPaths = { $output }
        Action = { $script:builds++; [IO.File]::WriteAllText($output, [IO.File]::ReadAllText($sourceFile)) }
    }
    if (-not (Invoke-DotfilesTrackedInstall @options)) { throw 'Initial operation was skipped.' }
    $receipt = Join-Path $stateDirectory 'fixture.json'
    $oldTime = [datetime]::new(2000, 1, 1, 0, 0, 0, [DateTimeKind]::Utc)
    [IO.File]::SetLastWriteTimeUtc($output, $oldTime)
    [IO.File]::SetLastWriteTimeUtc($receipt, $oldTime)
    & {
        function Write-Host {}
        foreach ($iteration in 1..1000) {
            if (Invoke-DotfilesTrackedInstall @options) { throw "Unchanged run $iteration did work." }
        }
    }
    if ($script:builds -ne 1 -or (Get-Item $output).LastWriteTimeUtc -ne $oldTime -or
        (Get-Item $receipt).LastWriteTimeUtc -ne $oldTime) { throw 'No-op runs mutated outputs or completion state.' }
    Write-Host 'PASS: 1000 unchanged runs do not execute actions or rewrite outputs/receipts'

    [IO.File]::WriteAllText($sourceFile, 'second')
    [void](Invoke-DotfilesTrackedInstall @options)
    Remove-Item -LiteralPath $output
    [void](Invoke-DotfilesTrackedInstall @options)
    [IO.File]::WriteAllText($output, 'corrupted')
    [void](Invoke-DotfilesTrackedInstall @options)
    if ($script:builds -ne 4 -or [IO.File]::ReadAllText($output) -ne 'second') {
        throw 'Changed inputs, missing outputs, or modified outputs were not reconciled.'
    }
    Write-Host 'PASS: changed inputs and missing/modified outputs rerun exactly the affected operation'

    $saved = [IO.File]::ReadAllText($receipt)
    [IO.File]::WriteAllText($sourceFile, 'third')
    $failed = $false
    try { Invoke-DotfilesTrackedInstall @options -Action { throw 'Expected failure' } } catch {
        if ($_.ToString() -notmatch 'Expected failure') { throw }
        $failed = $true
    }
    if (-not $failed -or [IO.File]::ReadAllText($receipt) -cne $saved) {
        throw 'Failed operations must not update their completion state.'
    }
    $failed = $false
    try {
        Invoke-DotfilesTrackedInstall -Name 'missing-output' -InputFiles @($sourceFile) `
            -StateDirectory $stateDirectory -OutputPaths { Join-Path $temporary 'never-created' } -Action {}
    } catch {
        if ($_.ToString() -notmatch 'required outputs') { throw }
        $failed = $true
    }
    if (-not $failed -or (Test-Path (Join-Path $stateDirectory 'missing-output.json'))) {
        throw 'Missing outputs must not be recorded as success.'
    }
    Write-Host 'PASS: failed and incomplete operations never acquire successful receipts'

    $packages = Join-Path $temporary 'packages'
    $folderOptions = @{
        Name = 'folders'; StateDirectory = $stateDirectory; OutputPaths = { $packages }
        Action = { [void][IO.Directory]::CreateDirectory((Join-Path $packages 'dependency')) }
    }
    [void](Invoke-DotfilesTrackedInstall @folderOptions)
    if (Invoke-DotfilesTrackedInstall @folderOptions) { throw 'Unchanged dependency folders reran installation.' }
    Remove-Item -LiteralPath (Join-Path $packages 'dependency')
    if (-not (Invoke-DotfilesTrackedInstall @folderOptions)) { throw 'Missing dependency folder was not repaired.' }
    Write-Host 'PASS: missing dependency directories invalidate completion state'

    if (-not (Set-DotfilesInstallContent -Path $output -Content 'content')) { throw 'Changed content was skipped.' }
    [IO.File]::SetLastWriteTimeUtc($output, $oldTime)
    if ((Set-DotfilesInstallContent -Path $output -Content 'content') -or
        (Get-Item $output).LastWriteTimeUtc -ne $oldTime) { throw 'Identical text was rewritten.' }

    $jsonSource = Join-Path $temporary 'source.json'
    $jsonTarget = Join-Path $temporary 'generated.json'
    [IO.File]::WriteAllText($jsonSource, '{"setting":true}')
    & node (Join-Path $PSScriptRoot 'merge-json.mjs') $jsonTarget $jsonSource
    if ($LASTEXITCODE -ne 0) { throw 'Initial JSON composition failed.' }
    [IO.File]::SetLastWriteTimeUtc($jsonTarget, $oldTime)
    & node (Join-Path $PSScriptRoot 'merge-json.mjs') $jsonTarget $jsonSource
    if ($LASTEXITCODE -ne 0 -or (Get-Item $jsonTarget).LastWriteTimeUtc -ne $oldTime) {
        throw 'Identical composed JSON was rewritten.'
    }
    [IO.File]::WriteAllText($jsonSource, '{"setting":false}')
    & node (Join-Path $PSScriptRoot 'merge-json.mjs') $jsonTarget $jsonSource
    if ($LASTEXITCODE -ne 0 -or (Get-Content $jsonTarget -Raw | ConvertFrom-Json).setting -ne $false) {
        throw 'Changed JSON inputs were not applied.'
    }
    Write-Host 'PASS: managed text and layered JSON write only changed content'

    & {
        $previousProfile = $env:USERPROFILE
        try {
            $env:USERPROFILE = Join-Path $temporary 'nushell-home'
            $autoload = Join-Path $env:USERPROFILE 'autoload'
            $layers = Join-Path $env:USERPROFILE '.config\dotfiles\layers.d'
            foreach ($name in @('first', 'second')) {
                $shell = Join-Path $layers "$name\shell"
                [void][IO.Directory]::CreateDirectory($shell)
                [IO.File]::WriteAllText((Join-Path $shell 'init.nu'), '# private fixture')
            }
            $links = [Collections.Generic.List[string]]::new()
            function Test-NushellAutoload { $autoload }
            function Get-Command($Name, $ErrorAction) {
                if ($Name -eq 'nu') { [pscustomobject]@{ Source = 'Test-NushellAutoload' } }
            }
            function New-Item {
                param($ItemType, $Path, $Target, [switch]$Force)
                if ($ItemType -eq 'SymbolicLink') { $links.Add($Path) }
                Microsoft.PowerShell.Management\New-Item @PSBoundParameters
            }
            & "$PSScriptRoot\install-nushell.ps1"
            if ($links.Count -ne 3) { throw 'Public and both private Nushell links were not created.' }
            $links.Clear()
            $userConfig = Join-Path $autoload '50-layer-user.nu'
            [IO.File]::WriteAllText($userConfig, '# user-owned fixture')
            & "$PSScriptRoot\install-nushell.ps1"
            if ($links.Count) { throw 'Repeated Nushell installation recreated private layer links.' }
            Remove-Item -LiteralPath $layers -Recurse -Force
            & "$PSScriptRoot\install-nushell.ps1"
            $remaining = @(Get-ChildItem -LiteralPath $autoload -Filter '50-layer-*.nu' -Force)
            if ($links.Count -or $remaining.Count -ne 1 -or $remaining[0].FullName -ne $userConfig -or
                [IO.File]::ReadAllText($userConfig) -cne '# user-owned fixture') {
                throw 'Removed Nushell layers left stale links or changed a user-owned file.'
            }
            Write-Host 'PASS: multiple Nushell layers remain no-ops; removing all layers cleans only managed links'
        } finally {
            $env:USERPROFILE = $previousProfile
        }
    }

    & {
        $previousLocal = $env:LOCALAPPDATA
        $previousRoot = $env:CARGO_INSTALL_ROOT
        try {
            $env:LOCALAPPDATA = $temporary
            $env:CARGO_INSTALL_ROOT = Join-Path $temporary 'cargo'
            $crate = Join-Path $temporary 'crate'
            [void][IO.Directory]::CreateDirectory((Join-Path $crate 'src'))
            [IO.File]::WriteAllText((Join-Path $crate 'Cargo.toml'), '[package]')
            [IO.File]::WriteAllText((Join-Path $crate 'src\main.rs'), 'fn main() {}')
            $cargoCalls = [Collections.Generic.List[string]]::new()
            function Get-Command($Name, $ErrorAction, $CommandType) {
                if ($Name -eq 'sys.exe') {
                    $file = Join-Path $env:CARGO_INSTALL_ROOT 'bin\sys.exe'
                    if (Test-Path -LiteralPath $file) { [pscustomobject]@{ Source = $file } }
                } else { Microsoft.PowerShell.Core\Get-Command @PSBoundParameters }
            }
            function rustc { $global:LASTEXITCODE = 0; 'rustc fixture'; 'host: aarch64-pc-windows-msvc' }
            function cargo {
                $cargoCalls.Add(($args -join ' '))
                if ($args -notcontains '--locked' -or $args -contains '--root') { throw 'Cargo must preserve its configured installation root.' }
                $bin = Join-Path $env:CARGO_INSTALL_ROOT 'bin'
                [void][IO.Directory]::CreateDirectory($bin)
                [IO.File]::WriteAllText((Join-Path $bin 'sys.exe'), 'fixture executable')
                [IO.File]::WriteAllText((Join-Path $bin 'companion.exe'), 'fixture companion')
                $sourceUri = [uri]::new([IO.Path]::GetFullPath($crate)).AbsoluteUri
                $metadata = @{ installs = @{ "sys 0.1.0 (path+$sourceUri)" = @{} } } | ConvertTo-Json -Depth 4
                [IO.File]::WriteAllText((Join-Path $env:CARGO_INSTALL_ROOT '.crates2.json'), $metadata)
                $global:LASTEXITCODE = 0
            }
            if (-not (Install-DotfilesRustTool -Name sys -ToolDirectory $crate)) { throw 'Initial Rust install skipped.' }
            if (Install-DotfilesRustTool -Name sys -ToolDirectory $crate) { throw 'Unchanged Rust tool reinstalled.' }
            [IO.File]::WriteAllText((Join-Path $crate 'src\new.rs'), 'pub fn added() {}')
            [void](Install-DotfilesRustTool -Name sys -ToolDirectory $crate)
            Remove-Item -LiteralPath (Join-Path $env:CARGO_INSTALL_ROOT 'bin\sys.exe')
            [void](Install-DotfilesRustTool -Name sys -ToolDirectory $crate)
            if ($cargoCalls.Count -ne 3) { throw 'Rust source changes or deleted binary did not trigger exactly one rebuild.' }
            [void](Install-DotfilesRustTool -Name sys -ToolDirectory $crate -BinaryNames @('sys', 'companion'))
            if (Install-DotfilesRustTool -Name sys -ToolDirectory $crate -BinaryNames @('sys', 'companion')) {
                throw 'Unchanged multi-binary package reinstalled.'
            }
            Remove-Item -LiteralPath (Join-Path $env:CARGO_INSTALL_ROOT 'bin\companion.exe')
            [void](Install-DotfilesRustTool -Name sys -ToolDirectory $crate -BinaryNames @('sys', 'companion'))
            if ($cargoCalls.Count -ne 5) { throw 'A missing companion frontend did not invalidate the package output receipt.' }
            Write-Host 'PASS: Rust tools skip unchanged builds and rebuild for new sources or a missing executable'
        } finally {
            $env:LOCALAPPDATA = $previousLocal
            $env:CARGO_INSTALL_ROOT = $previousRoot
        }
    }

    & {
        function Get-Command { [pscustomobject]@{ Source = 'fixture' } }
        function dotnet { $global:LASTEXITCODE = 0; $sdk }
        foreach ($case in @(
            @{ Version = '10.0.404 [C:\dotnet\sdk]'; Expected = $true },
            @{ Version = '9.0.321 [C:\dotnet\sdk]'; Expected = $false },
            @{ Version = '10.0.100-preview.1 [C:\dotnet\sdk]'; Expected = $false }
        )) {
            $sdk = $case.Version
            if ((Test-DotfilesPrerequisite -Id 'Microsoft.DotNet.SDK.10') -ne $case.Expected) {
                throw "SDK baseline was not checked correctly: $sdk"
            }
        }
        Write-Host 'PASS: SDK prerequisite checks require the stable declared SDK, not a legacy or preview installation'
    }
} finally {
    $global:LASTEXITCODE = $previousExit
    Remove-Item -LiteralPath $temporary -Recurse -Force
}
