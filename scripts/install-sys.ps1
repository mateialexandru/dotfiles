# Build and install the compiled cross-platform dotfiles operations CLI.

$dotfilesDir = Split-Path -Parent $PSScriptRoot
$toolDir = Join-Path (Join-Path $dotfilesDir "tools") "sys"
. "$PSScriptRoot\install-state.ps1"
[void](Install-DotfilesRustTool -Name sys -ToolDirectory $toolDir)
