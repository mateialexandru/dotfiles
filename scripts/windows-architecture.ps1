#Requires -Version 7.3

function Get-DotfilesWindowsArchitecture {
    switch ([Runtime.InteropServices.RuntimeInformation]::OSArchitecture) {
        'Arm64' { 'arm64' }
        'X64' { 'x64' }
        default { throw 'Dotfiles requires x64 or ARM64 Windows.' }
    }
}

function Get-DotfilesWingetArchitecture {
    param([Parameter(Mandatory)][string]$Id)

    $architecture = Get-DotfilesWindowsArchitecture
    if ($Id -eq 'DEVCOM.JetBrainsMonoNerdFont') { return 'neutral' }
    # These catalog packages do not currently publish Windows ARM64 installers.
    if ($architecture -eq 'arm64' -and $Id -in @(
        'JohnMacFarlane.Pandoc', 'koalaman.shellcheck',
        'Graphviz.Graphviz', 'mvdan.shfmt', 'gnuplot.gnuplot'
    )) {
        Write-Warning "$Id has no ARM64 WinGet installer; using its x64 emulation fallback."
        return 'x64'
    }
    return $architecture
}
