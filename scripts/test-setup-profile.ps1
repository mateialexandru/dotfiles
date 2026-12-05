# Offline profile migration and recovery regressions.
$ErrorActionPreference = 'Stop'
$tokens = $null
$errors = $null
$ast = [System.Management.Automation.Language.Parser]::ParseFile(
    (Join-Path $PSScriptRoot 'setup-profile.ps1'), [ref]$tokens, [ref]$errors)
if ($errors.Count) { throw "Profile setup parse errors: $errors" }
$definition = $ast.Find({
    param($node)
    $node -is [System.Management.Automation.Language.FunctionDefinitionAst] -and
    $node.Name -eq 'Move-ProfileLocal'
}, $true)
. ([scriptblock]::Create($definition.Extent.Text))

function Assert-True($condition, $message) {
    if (-not $condition) { throw $message }
}

$fixture = Join-Path ([IO.Path]::GetTempPath()) ("dotfiles-profile-" + [guid]::NewGuid().ToString('N'))
try {
    $roaming = Join-Path $fixture 'Documents\PowerShell\Microsoft.PowerShell_profile.ps1'
    $local = Join-Path $fixture 'Local\PowerShell\7\profile.ps1'
    $Force = $false
    Move-ProfileLocal -RoamingProfile $roaming -LocalProfile $local -Label 'Test'
    Assert-True ((Test-Path $roaming) -and (Test-Path $local)) 'Fresh setup did not create both profiles'
    $stub = Get-Content $roaming -Raw
    Assert-True ($stub.Contains($local)) 'Stub does not load the local profile'
    Write-Host 'PASS: fresh setup creates missing parent directories'

    foreach ($Force in @($false, $true)) {
        Remove-Item -LiteralPath $local
        Move-ProfileLocal -RoamingProfile $roaming -LocalProfile $local -Label 'Test'
        Assert-True (Test-Path $local) 'Existing stub did not recover its missing local profile'
        Assert-True ([string]::IsNullOrWhiteSpace((Get-Content $local -Raw))) 'Stub was migrated into its own target'
    }
    Write-Host 'PASS: orphaned stubs recover without self-recursion, with and without Force'

    Set-Content $roaming 'function Test-Profile { "preserved" }'
    $Force = $false
    Move-ProfileLocal -RoamingProfile $roaming -LocalProfile $local -Label 'Test'
    $hash = (Get-FileHash $local).Hash
    foreach ($Force in @($false, $true)) {
        Move-ProfileLocal -RoamingProfile $roaming -LocalProfile $local -Label 'Test'
        Assert-True ((Get-FileHash $local).Hash -eq $hash) 'Rerunning setup changed migrated profile content'
    }
    Assert-True ((Get-Content $local -Raw).Contains('Test-Profile')) 'Existing profile content was lost'
    Write-Host 'PASS: migration preserves content and repeated/forced setup is idempotent'
} finally {
    if (Test-Path -LiteralPath $fixture) { Remove-Item -LiteralPath $fixture -Recurse -Force }
}
