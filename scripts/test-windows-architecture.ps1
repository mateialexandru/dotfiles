#Requires -Version 7.3
# Offline architecture selection and transactional Roslyn installation tests.
[Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSUseDeclaredVarsMoreThanAssignments', '',
    Justification = 'Fixture variables are consumed by the scripts and test doubles under test.')]
[CmdletBinding()]
param()
$ErrorActionPreference = 'Stop'
. "$PSScriptRoot\windows-architecture.ps1"

foreach ($architecture in @('arm64', 'x64')) {
    & {
        function Get-DotfilesWindowsArchitecture { $architecture }
        foreach ($id in @(
            'OpenJS.NodeJS.LTS', 'Microsoft.DotNet.SDK.10', 'Microsoft.OpenJDK.21',
            'Kitware.CMake', 'Rustlang.Rustup', 'Nushell.Nushell', 'BurntSushi.ripgrep.MSVC',
            'sharkdp.fd', 'junegunn.fzf', 'ajeetdsouza.zoxide', 'jqlang.jq', 'LLVM.LLVM',
            'ImageMagick.ImageMagick', 'astral-sh.uv', 'astral-sh.ruff', 'unknown.package'
        )) {
            if ((Get-DotfilesWingetArchitecture -Id $id) -ne $architecture) {
                throw "$id did not select the native $architecture installer."
            }
        }
        foreach ($id in @(
            'JohnMacFarlane.Pandoc', 'koalaman.shellcheck',
            'Graphviz.Graphviz', 'mvdan.shfmt', 'gnuplot.gnuplot'
        )) {
            $warnings = @()
            $selected = Get-DotfilesWingetArchitecture -Id $id -WarningAction SilentlyContinue -WarningVariable warnings
            if ($selected -ne 'x64' -or $warnings.Count -ne [int]($architecture -eq 'arm64')) {
                throw "$id did not report its emulation fallback correctly."
            }
        }
        if ((Get-DotfilesWingetArchitecture -Id 'DEVCOM.JetBrainsMonoNerdFont') -ne 'neutral') {
            throw 'Fonts must remain architecture neutral.'
        }
    }
    Write-Host "PASS: $architecture package selection and explicit fallbacks"
}

$originalLocalAppData = $env:LOCALAPPDATA
$directory = Join-Path ([IO.Path]::GetTempPath()) ("dotfiles-architecture-" + [guid]::NewGuid().ToString('N'))
$nativeRid = 'win-' + (Get-DotfilesWindowsArchitecture)
$otherRid = if ($nativeRid -eq 'win-arm64') { 'win-x64' } else { 'win-arm64' }
New-Item -ItemType Directory -Path $directory | Out-Null
try {
    foreach ($case in @(
        'existing-native', 'existing-other', 'fresh', 'reinstall', 'download-failure',
        'wrong-package', 'missing-deps', 'ambiguous-package', 'promotion-failure'
    )) {
        & {
            $env:LOCALAPPDATA = Join-Path $directory $case
            $installed = Join-Path $env:LOCALAPPDATA 'roslyn-lsp'
            $dllName = 'Microsoft.CodeAnalysis.LanguageServer.dll'
            $depsName = 'Microsoft.CodeAnalysis.LanguageServer.deps.json'
            $downloads = [Collections.Generic.List[string]]::new()
            New-Item -ItemType Directory -Path $installed -Force | Out-Null
            if ($case -ne 'fresh') {
                Set-Content -LiteralPath (Join-Path $installed $dllName) -Value 'original-server'
                $rid = if ($case -eq 'existing-native') { $nativeRid } else { $otherRid }
                @{ runtimeTarget = @{ name = ".NETCoreApp,Version=v9.0/$rid" } } |
                    ConvertTo-Json | Set-Content -LiteralPath (Join-Path $installed $depsName)
            }
            function Invoke-WebRequest {
                [Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSAvoidOverwritingBuiltInCmdlets', '',
                    Justification = 'Prevent network access during offline installer tests.')]
                param($Uri, $OutFile, [switch]$UseBasicParsing)
                if (-not $UseBasicParsing) { throw 'Unexpected download invocation.' }
                $downloads.Add($Uri)
                if ($case -eq 'download-failure') { throw 'Simulated download failure' }
                $fixture = Join-Path $env:LOCALAPPDATA 'fixture'
                $server = Join-Path $fixture 'content'
                New-Item -ItemType Directory -Path $server -Force | Out-Null
                Set-Content -LiteralPath (Join-Path $server $dllName) -Value 'native-server'
                $reference = Join-Path $fixture 'lib\net9.0'
                New-Item -ItemType Directory -Path $reference -Force | Out-Null
                Set-Content -LiteralPath (Join-Path $reference $dllName) -Value 'reference-assembly'
                if ($case -ne 'missing-deps') {
                    $rid = if ($case -eq 'wrong-package') { $otherRid } else { $nativeRid }
                    @{ runtimeTarget = @{ name = ".NETCoreApp,Version=v9.0/$rid" } } |
                        ConvertTo-Json | Set-Content -LiteralPath (Join-Path $server $depsName)
                }
                if ($case -eq 'ambiguous-package') {
                    Set-Content -LiteralPath (Join-Path $fixture $dllName) -Value 'duplicate-server'
                    Copy-Item -LiteralPath (Join-Path $server $depsName) -Destination (Join-Path $fixture $depsName)
                }
                Compress-Archive -Path "$fixture\*" -DestinationPath $OutFile
            }
            function Move-Item {
                [Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSAvoidOverwritingBuiltInCmdlets', '',
                    Justification = 'Inject a promotion failure to verify rollback.')]
                [Diagnostics.CodeAnalysis.SuppressMessageAttribute('PSUseShouldProcessForStateChangingFunctions', '',
                    Justification = 'This test double only forwards fixture moves.')]
                param($LiteralPath, $Destination)
                if ($case -eq 'promotion-failure' -and $LiteralPath.EndsWith('\content')) {
                    throw 'Simulated promotion failure'
                }
                Microsoft.PowerShell.Management\Move-Item -LiteralPath $LiteralPath -Destination $Destination
            }
            $failure = $null
            try {
                & "$PSScriptRoot\install-roslyn-lsp.ps1" -Reinstall:($case -notlike 'existing-*')
            } catch { $failure = $_ }
            $expectedFailure = $case -notin @('existing-native', 'fresh', 'reinstall')
            if (($null -ne $failure) -ne $expectedFailure) { throw "Unexpected ${case}: $failure" }
            if ($downloads.Count -ne [int]($case -notlike 'existing-*')) {
                throw "Unexpected download count for $case"
            }
            foreach ($url in $downloads) {
                if (-not $url.EndsWith("Microsoft.CodeAnalysis.LanguageServer.$nativeRid/5.0.0-1.25277.114")) {
                    throw "Wrong Roslyn download: $url"
                }
            }
            $expected = if ($case -in @('fresh', 'reinstall')) { 'native-server' } else { 'original-server' }
            if ((Get-Content -LiteralPath (Join-Path $installed $dllName) -Raw).Trim() -ne $expected) {
                throw "Existing server was not preserved correctly for $case"
            }
            if (@(Get-ChildItem -LiteralPath $env:LOCALAPPDATA -Filter 'roslyn-lsp-staging-*').Count) {
                throw "Staging or backup leaked for $case"
            }
        }
        Write-Host "PASS: Roslyn $case"
    }
} finally {
    $env:LOCALAPPDATA = $originalLocalAppData
    Remove-Item -LiteralPath $directory -Recurse -Force
}
