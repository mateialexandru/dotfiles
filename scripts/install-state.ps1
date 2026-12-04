# Change tracking for expensive Windows provisioning operations.

function Set-DotfilesInstallContent {
    param([string]$Path, [string]$Content)
    if ((Test-Path -LiteralPath $Path -PathType Leaf) -and
        [IO.File]::ReadAllText($Path) -ceq $Content) { return $false }
    [void][IO.Directory]::CreateDirectory((Split-Path $Path -Parent))
    $temporary = "$Path.$([guid]::NewGuid().ToString('N')).tmp"
    try {
        [IO.File]::WriteAllText($temporary, $Content, [Text.UTF8Encoding]::new($false))
        [IO.File]::Move($temporary, $Path, $true)
    } finally {
        if (Test-Path -LiteralPath $temporary) { Remove-Item -LiteralPath $temporary -Force }
    }
    return $true
}

function Get-DotfilesInstallFingerprint {
    param([string[]]$Files, [string[]]$Values)
    $parts = @('1') + @($Values)
    foreach ($path in @($Files | Sort-Object -Unique)) {
        $parts += [IO.Path]::GetFullPath($path)
        $parts += if (Test-Path -LiteralPath $path -PathType Leaf) {
            (Get-FileHash -LiteralPath $path -Algorithm SHA256 -ErrorAction Stop).Hash
        } elseif (Test-Path -LiteralPath $path -PathType Container) {
            'directory'
            @(Get-ChildItem -LiteralPath $path -Force -ErrorAction Stop | Sort-Object Name |
                Select-Object -ExpandProperty Name) -join "`n"
        } else { 'missing' }
    }
    $sha = [Security.Cryptography.SHA256]::Create()
    try { [Convert]::ToHexString($sha.ComputeHash([Text.Encoding]::UTF8.GetBytes(($parts -join "`n")))) }
    finally { $sha.Dispose() }
}

function Invoke-DotfilesTrackedInstall {
    param(
        [string]$Name,
        [string[]]$InputFiles,
        [string[]]$InputValues,
        [scriptblock]$OutputPaths,
        [scriptblock]$Action,
        [string]$StateDirectory = (Join-Path $env:LOCALAPPDATA 'dotfiles\install-state')
    )
    if ($Name -notmatch '^[a-z0-9-]+$') { throw 'Invalid installer operation name.' }
    $statePath = Join-Path $StateDirectory "$Name.json"
    $inputHash = Get-DotfilesInstallFingerprint -Files $InputFiles -Values $InputValues
    $outputs = @(& $OutputPaths)
    $outputsPresent = $outputs.Count -gt 0 -and
        @($outputs | Where-Object { -not (Test-Path -LiteralPath $_) }).Count -eq 0
    $outputHash = if ($outputsPresent) { Get-DotfilesInstallFingerprint -Files $outputs }
    if (Test-Path -LiteralPath $statePath -PathType Leaf) {
        $state = Get-Content -LiteralPath $statePath -Raw | ConvertFrom-Json
        if ($outputsPresent -and $state.inputHash -ceq $inputHash -and $state.outputHash -ceq $outputHash) {
            Write-Host "Already current: $Name" -ForegroundColor Gray
            return $false
        }
    }
    & $Action | ForEach-Object { Write-Host $_ }
    $outputs = @(& $OutputPaths)
    if (-not $outputs.Count -or
        @($outputs | Where-Object { -not (Test-Path -LiteralPath $_) }).Count) {
        throw "$Name returned without its required outputs; no completion state was saved."
    }
    $state = @{ inputHash = $inputHash; outputHash = Get-DotfilesInstallFingerprint -Files $outputs }
    [void](Set-DotfilesInstallContent -Path $statePath -Content ($state | ConvertTo-Json))
    return $true
}

function Install-DotfilesRustTool {
    param([string]$Name, [string]$ToolDirectory, [string[]]$BinaryNames = @($Name))
    if (-not (Get-Command cargo -ErrorAction SilentlyContinue)) { throw 'cargo is required.' }
    $root = if ($env:CARGO_INSTALL_ROOT) { $env:CARGO_INSTALL_ROOT }
        elseif ($env:CARGO_HOME) { $env:CARGO_HOME }
        else { Join-Path $env:USERPROFILE '.cargo' }
    $toolName = $Name
    $inputs = @(Get-ChildItem -LiteralPath $ToolDirectory -File -ErrorAction Stop |
        Where-Object { $_.Name -in @('Cargo.toml', 'Cargo.lock', 'build.rs') } |
        Select-Object -ExpandProperty FullName)
    $inputs += @(Get-ChildItem -LiteralPath (Join-Path $ToolDirectory 'src') -Recurse -File -ErrorAction Stop |
        Select-Object -ExpandProperty FullName)
    $inputs += Join-Path $PSScriptRoot 'install-state.ps1'
    $cargoHome = if ($env:CARGO_HOME) { $env:CARGO_HOME } else { Join-Path $env:USERPROFILE '.cargo' }
    foreach ($directory in @($ToolDirectory, (Split-Path $PSScriptRoot -Parent))) {
        foreach ($configurationName in @('config', 'config.toml')) {
            $inputs += Join-Path $directory ".cargo\$configurationName"
        }
    }
    foreach ($configurationName in @('config', 'config.toml')) { $inputs += Join-Path $cargoHome $configurationName }
    $compiler = & rustc -vV
    if ($LASTEXITCODE -ne 0) { throw 'Could not identify the Rust toolchain.' }
    $values = @($compiler) + @($root, $env:CARGO_BUILD_TARGET, $env:RUSTFLAGS, $env:CARGO_ENCODED_RUSTFLAGS) + $BinaryNames
    Invoke-DotfilesTrackedInstall -Name "rust-$Name" -InputFiles $inputs -InputValues $values `
        -OutputPaths {
            $command = Get-Command "$toolName.exe" -CommandType Application -ErrorAction SilentlyContinue
            if ($command) {
                $metadata = Join-Path (Split-Path (Split-Path $command.Source -Parent) -Parent) '.crates2.json'
                if (Test-Path -LiteralPath $metadata -PathType Leaf) {
                    $installed = (Get-Content -LiteralPath $metadata -Raw | ConvertFrom-Json).installs
                    foreach ($entry in $installed.PSObject.Properties) {
                        if ($entry.Name -match "^$([regex]::Escape($toolName)) \S+ \(path\+(.+)\)$") {
                            $source = ([uri]$Matches[1]).LocalPath
                            if ([IO.Path]::GetFullPath($source).TrimEnd('\') -eq
                                [IO.Path]::GetFullPath($ToolDirectory).TrimEnd('\')) {
                                foreach ($binary in $BinaryNames) { Join-Path (Split-Path $command.Source) "$binary.exe" }
                                break
                            }
                        }
                    }
                }
            }
        } -Action {
            & cargo install --locked --force --path $ToolDirectory
            if ($LASTEXITCODE -ne 0) { throw "Could not install $Name (exit $LASTEXITCODE)." }
        }
}

function Test-DotfilesPrerequisite {
    param([string]$Id)
    if ($Id -eq 'Microsoft.DotNet.SDK.10') {
        if (-not (Get-Command dotnet -CommandType Application -ErrorAction SilentlyContinue)) { return $false }
        $sdks = @(& dotnet --list-sdks)
        if ($LASTEXITCODE -ne 0) { throw 'Could not inspect installed .NET SDKs.' }
        return @($sdks -match '^10\.\d+\.\d+\s+\[').Count -gt 0
    }
    if ($Id -eq 'DEVCOM.JetBrainsMonoNerdFont') {
        if (-not $IsWindows) { return $false }
        foreach ($hive in @('HKCU:', 'HKLM:')) {
            $key = "$hive\Software\Microsoft\Windows NT\CurrentVersion\Fonts"
            if (-not (Test-Path -LiteralPath $key)) { continue }
            $fonts = Get-ItemProperty -LiteralPath $key -ErrorAction Stop
            foreach ($font in $fonts.PSObject.Properties) {
                if ($font.Name -notmatch 'JetBrains.*(?:Nerd|NF)') { continue }
                $file = [string]$font.Value
                if (-not [IO.Path]::IsPathRooted($file)) { $file = Join-Path $env:WINDIR "Fonts\$file" }
                if (Test-Path -LiteralPath $file -PathType Leaf) { return $true }
            }
        }
        return $false
    }
    $commands = @{
        'OpenJS.NodeJS.LTS' = 'node'; 'Microsoft.OpenJDK.21' = 'java'
        'Kitware.CMake' = 'cmake'; 'Rustlang.Rustup' = 'rustup'; 'Nushell.Nushell' = 'nu'
        'BurntSushi.ripgrep.MSVC' = 'rg'; 'sharkdp.fd' = 'fd'; 'junegunn.fzf' = 'fzf'
        'ajeetdsouza.zoxide' = 'zoxide'; 'jqlang.jq' = 'jq'; 'LLVM.LLVM' = 'clang-format'
        'ImageMagick.ImageMagick' = 'magick'; 'JohnMacFarlane.Pandoc' = 'pandoc'
        'koalaman.shellcheck' = 'shellcheck'; 'Graphviz.Graphviz' = 'dot'; 'mvdan.shfmt' = 'shfmt'
    }
    return $commands.ContainsKey($Id) -and
        [bool](Get-Command $commands[$Id] -CommandType Application -ErrorAction SilentlyContinue)
}
