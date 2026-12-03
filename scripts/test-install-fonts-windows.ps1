# Offline font-archive tests: no downloads or real font registration.
$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.IO.Compression
Add-Type -AssemblyName System.IO.Compression.FileSystem
Add-Type 'public static class DotfilesFonts { public static bool FailActivation; public static int AddFontResource(string path) { return FailActivation ? 0 : 1; } }'

$tokens = $null
$errors = $null
$ast = [System.Management.Automation.Language.Parser]::ParseFile(
    (Join-Path $PSScriptRoot 'install-fonts-windows.ps1'), [ref]$tokens, [ref]$errors)
if ($errors.Count) { throw "Font installer parse errors: $errors" }
$definition = $ast.Find({
    param($node)
    $node -is [System.Management.Automation.Language.FunctionDefinitionAst] -and
    $node.Name -eq 'Install-FontArchive'
}, $true)
. ([scriptblock]::Create($definition.Extent.Text))
$releaseDefinition = $ast.Find({
    param($node)
    $node -is [System.Management.Automation.Language.FunctionDefinitionAst] -and
    $node.Name -eq 'Get-IosevkaAssetUrl'
}, $true)
. ([scriptblock]::Create($releaseDefinition.Extent.Text))

& {
    $previousExit = $global:LASTEXITCODE
    try {
        function Get-Command($Name, $CommandType, $ErrorAction) {
            if ($Name -ne 'gh') { throw "Unexpected command lookup: $Name" }
            if ($mode -ne 'public-api') { [pscustomobject]@{ Source = 'Test-GitHubApi' } }
        }
        function Test-GitHubApi {
            if (($args -join ' ') -eq 'auth status --hostname github.com') {
                $global:LASTEXITCODE = if ($mode -eq 'unauthenticated-gh') { 1 } else { 0 }
                return
            }
            if (($args -join ' ') -ne 'api --hostname github.com repos/be5invis/Iosevka/releases/latest') {
                throw "Unexpected GitHub request: $args"
            }
            $global:LASTEXITCODE = if ($mode -eq 'failed-gh') { 1 } else { 0 }
            $release | ConvertTo-Json -Depth 4
        }
        function Invoke-RestMethod($Uri, [switch]$UseBasicParsing) {
            if ($mode -notin @('public-api', 'unauthenticated-gh')) {
                throw 'Failed GitHub CLI requests must not fall back silently.'
            }
            if ($Uri -ne 'https://api.github.com/repos/be5invis/Iosevka/releases/latest') {
                throw "Unexpected public API request: $Uri"
            }
            $release
        }
        $url = 'https://example.invalid/PkgTTF-IosevkaAile-1.0.zip'
        $release = @{ assets = @(@{ name = 'PkgTTF-IosevkaAile-1.0.zip'; browser_download_url = $url }) }
        foreach ($mode in @('github-cli', 'public-api', 'unauthenticated-gh')) {
            if ((Get-IosevkaAssetUrl -Variant Aile) -ne $url) {
                throw "Incorrect Iosevka asset selection through $mode."
            }
            Write-Host "PASS: Iosevka release lookup through $mode"
        }
        $mode = 'failed-gh'
        $failed = $false
        try { Get-IosevkaAssetUrl -Variant Aile } catch {
            if ($_.ToString() -notmatch 'Could not resolve the Iosevka release through GitHub CLI') { throw }
            $failed = $true
        }
        if (-not $failed) { throw 'Failed GitHub CLI requests must stop font installation.' }
        Write-Host 'PASS: GitHub CLI failure propagates without an anonymous retry'
    } finally { $global:LASTEXITCODE = $previousExit }
}

$temporary = Join-Path ([IO.Path]::GetTempPath()) ("dotfiles-font-test-" + [guid]::NewGuid().ToString('N'))
New-Item -ItemType Directory -Path $temporary | Out-Null
$previousTemp = $env:TEMP
try {
    $env:TEMP = $temporary
    $fixture = Join-Path $temporary 'fixture.zip'
    $zip = [IO.Compression.ZipFile]::Open($fixture, [IO.Compression.ZipArchiveMode]::Create)
    try {
        foreach ($name in @('source/otf/FiraSans-Regular.otf', 'source/Other.ttf', 'source/glyphs/unused.glif')) {
            $writer = [IO.StreamWriter]::new($zip.CreateEntry($name).Open())
            try { $writer.Write('fixture font content') } finally { $writer.Dispose() }
        }
    } finally { $zip.Dispose() }

    $fontDir = Join-Path $temporary 'fonts'
    $fontRegistry = 'mock-font-registry'
    $installedFamilies = @()
    $script:registrations = @()
    $script:downloads = 0
    function Invoke-WebRequest($Uri, $OutFile, [switch]$UseBasicParsing) {
        $script:downloads++
        Copy-Item -LiteralPath $fixture -Destination $OutFile
    }
    function Expand-Archive { throw 'Whole source archives must not be extracted.' }
    function Set-ItemProperty($Path, $Name, $Value) {
        $script:registrations += @{ Name = $Name; Value = $Value }
    }
    Install-FontArchive -Name 'FiraSans' -Families @('Fira Sans') `
        -Url 'https://example.invalid/font.zip' -FileNamePattern 'FiraSans*.otf'
    $fonts = @(Get-ChildItem -LiteralPath $fontDir -File)
    if ($fonts.Count -ne 1 -or $fonts[0].Name -ne 'FiraSans-source-otf-FiraSans-Regular.otf') {
        throw 'Font selection or archive-relative naming changed.'
    }
    if ($script:registrations.Count -ne 1 -or
        $script:registrations[0].Name -ne 'FiraSans-source-otf-FiraSans-Regular.otf (OpenType)') {
        throw 'Selected font was not registered correctly.'
    }
    Write-Host 'PASS: extracts only matching fonts and preserves registration names'

    $loadedFont = [IO.File]::OpenRead($fonts[0].FullName)
    try {
        Install-FontArchive -Name 'FiraSans' -Families @('Fira Sans') `
            -Url 'https://example.invalid/font.zip' -FileNamePattern 'FiraSans*.otf'
    } finally { $loadedFont.Dispose() }
    Write-Host 'PASS: identical loaded fonts are reused without overwriting'

    [DotfilesFonts]::FailActivation = $true
    $failed = $false
    try {
        Install-FontArchive -Name 'FiraSans' -Families @('Fira Sans') `
            -Url 'https://example.invalid/font.zip' -FileNamePattern 'FiraSans*.otf'
    } catch {
        if ($_.ToString() -notmatch 'Windows could not activate font') { throw }
        $failed = $true
    } finally { [DotfilesFonts]::FailActivation = $false }
    if (-not $failed) { throw 'Font activation failures must stop reconciliation.' }
    Write-Host 'PASS: failed font activation does not report a successful install'

    Set-Content -LiteralPath $fonts[0].FullName -Value 'different font content'
    $failed = $false
    try {
        Install-FontArchive -Name 'FiraSans' -Families @('Fira Sans') `
            -Url 'https://example.invalid/font.zip' -FileNamePattern 'FiraSans*.otf'
    } catch {
        if ($_.ToString() -notmatch 'Existing font differs') { throw }
        $failed = $true
    }
    if (-not $failed) { throw 'Existing fonts with different bytes must not be overwritten.' }
    Write-Host 'PASS: differing existing fonts require explicit remediation'

    $failed = $false
    try {
        Install-FontArchive -Name 'Missing' -Families @('Missing') `
            -Url 'https://example.invalid/font.zip' -FileNamePattern 'missing*.otf'
    } catch {
        if ($_.ToString() -notmatch 'No usable font files') { throw }
        $failed = $true
    }
    if (-not $failed) { throw 'An archive without matching fonts must fail.' }
    if (Get-ChildItem -LiteralPath $temporary -Directory -Filter 'dotfiles-font-*') {
        throw 'Temporary font archives were not cleaned up.'
    }
    Write-Host 'PASS: missing font selections fail and clean up their archives'

    $installedFamilies = @('Iosevka NF', 'MonaspiceNe NF')
    $previousDownloads = $script:downloads
    Install-FontArchive -Name 'Aliases' -Families @('Iosevka Nerd Font', 'MonaspiceNe Nerd Font') `
        -Url 'https://example.invalid/font.zip'
    if ($script:downloads -ne $previousDownloads) {
        throw 'Installed Windows NF aliases must not trigger another download.'
    }
    Write-Host 'PASS: Windows short Nerd Font names are recognized'
} finally {
    $env:TEMP = $previousTemp
    Remove-Item -LiteralPath $temporary -Recurse -Force
}
