# Install Doom's icon font and optional font presets for the current Windows user.
# JetBrains Mono and Inter are installed by install-prerequisites.ps1 already.
$ErrorActionPreference = 'Stop'

. "$PSScriptRoot\fonts-windows.ps1"
. "$PSScriptRoot\emacs-windows.ps1"
Add-Type -AssemblyName System.IO.Compression.FileSystem

$fontDir = Join-Path $env:LOCALAPPDATA 'Microsoft\Windows\Fonts'
$fontRegistry = 'HKCU:\Software\Microsoft\Windows NT\CurrentVersion\Fonts'
if (-not (Test-Path -LiteralPath $fontRegistry)) {
    New-Item -Path $fontRegistry -Force | Out-Null
}
$script:dotfilesFontsChanged = $false
$installedFamilies = @(Get-DotfilesFontFamily)
$nerdFontsVersion = 'v3.4.0'
$mapleVersion = 'v7.9'
$libronVersion = 'v0.25'

function Get-IosevkaAssetUrl {
    param([Parameter(Mandatory)][string]$Variant)
    $gh = Get-Command gh -CommandType Application -ErrorAction SilentlyContinue
    $authenticated = $false
    if ($gh) {
        & $gh.Source auth status --hostname github.com *> $null
        $authenticated = $LASTEXITCODE -eq 0
    }
    if ($authenticated) {
        $json = & $gh.Source api --hostname github.com repos/be5invis/Iosevka/releases/latest
        if ($LASTEXITCODE -ne 0) {
            throw "Could not resolve the Iosevka release through GitHub CLI (exit $LASTEXITCODE)."
        }
        $release = ($json -join "`n") | ConvertFrom-Json
    } else {
        $release = Invoke-RestMethod 'https://api.github.com/repos/be5invis/Iosevka/releases/latest' -UseBasicParsing
    }
    $asset = $release.assets | Where-Object {
        $_.name -match "^PkgTTF-Iosevka$Variant-[0-9].*\.zip$"
    } | Select-Object -First 1
    if (-not $asset) { throw "No Iosevka $Variant font archive found in the latest release." }
    return $asset.browser_download_url
}

function Install-FontArchive {
    param(
        [Parameter(Mandatory)][string]$Name,
        [Parameter(Mandatory)][string[]]$Families,
        [Parameter(Mandatory)][string]$Url,
        [string]$FileNamePattern = '*'
    )

    if (@($Families | Where-Object {
        $_ -notin $installedFamilies -and
        ($_ -replace ' Nerd Font$', ' NF') -notin $installedFamilies
    }).Count -eq 0) {
        Write-Host "  $Name already installed; skipping." -ForegroundColor Gray
        return
    }

    Write-Host "  Downloading $Name from $Url ..." -ForegroundColor Yellow
    $work = Join-Path $env:TEMP ("dotfiles-font-" + [guid]::NewGuid().ToString('N'))
    New-Item -ItemType Directory -Path $work -Force | Out-Null
    try {
        $archive = Join-Path $work 'font.zip'
        Invoke-WebRequest -Uri $Url -OutFile $archive -UseBasicParsing
        $zip = [IO.Compression.ZipFile]::OpenRead($archive)
        try {
            # Source archives may contain thousands of glyph files we never use.
            $fonts = @($zip.Entries | Where-Object {
                [IO.Path]::GetExtension($_.Name) -in @('.ttf', '.otf') -and
                $_.Name -like $FileNamePattern
            })
            if ($fonts.Count -eq 0) { throw "No usable font files found in $Name archive." }

            New-Item -ItemType Directory -Path $fontDir -Force | Out-Null
            foreach ($font in $fonts) {
                # Prefix names so archives with similarly named faces do not overwrite each other.
                $safeName = ($font.FullName -replace '[\\/:*?"<>|]', '-')
                $destination = Join-Path $fontDir "$Name-$safeName"
                if (Test-Path -LiteralPath $destination -PathType Leaf) {
                    # Loaded Windows fonts cannot be overwritten, even with identical bytes.
                    $stream = $font.Open()
                    $sha256 = [Security.Cryptography.SHA256]::Create()
                    try {
                        $expected = [BitConverter]::ToString($sha256.ComputeHash($stream)).Replace('-', '')
                    } finally {
                        $stream.Dispose()
                        $sha256.Dispose()
                    }
                    if ((Get-FileHash -LiteralPath $destination -Algorithm SHA256).Hash -ne $expected) {
                        throw "Existing font differs from the archive; refusing to replace a possibly loaded font: $destination"
                    }
                } else {
                    [IO.Compression.ZipFileExtensions]::ExtractToFile($font, $destination, $false)
                }
                $kind = if ([IO.Path]::GetExtension($font.Name) -eq '.otf') { 'OpenType' } else { 'TrueType' }
                Set-ItemProperty -Path $fontRegistry -Name "$Name-$safeName ($kind)" -Value $destination
                if ([DotfilesFonts]::AddFontResource($destination) -eq 0) {
                    throw "Windows could not activate font: $destination"
                }
            }
            Write-Host "  Installed $($fonts.Count) $Name font files for this user." -ForegroundColor Green
            $script:dotfilesFontsChanged = $true
        } finally {
            $zip.Dispose()
        }
    } finally {
        Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue
    }
}

function Update-DotfilesEmacsFontCache {
    param([bool]$Changed)
    $serverFile = Join-Path $env:USERPROFILE '.config\emacs\server\server'
    if (-not (Test-Path -LiteralPath $serverFile -PathType Leaf)) { return }
    $runtime = Get-DotfilesEmacsRuntime
    if (-not (Test-DotfilesDoomServer -ClientPath $runtime.Client -ServerFile $serverFile -TimeoutMilliseconds 5000)) {
        Write-Host 'No responding Doom session; installed fonts will be used at next launch.' -ForegroundColor Gray
        return
    }
    $expression = @'
(let ((frame (seq-find (lambda (f) (eq (framep f) 'w32)) (frame-list))))
  (if (not frame)
      '(:gui nil :refreshed nil)
    (with-selected-frame frame
      (let ((definition
             (with-temp-buffer
               (insert-file-contents (expand-file-name "config-windows.el" doom-user-dir))
               (search-forward "(defun my/windows-apply-icon-font")
               (goto-char (match-beginning 0))
               (read (current-buffer)))))
        (unless (and (fboundp 'my/windows-apply-icon-font)
                     (equal definition (get 'my/windows-apply-icon-font 'dotfiles-definition)))
          (eval definition t)
          (put 'my/windows-apply-icon-font 'dotfiles-definition definition)
          (add-hook 'after-make-frame-functions #'my/windows-apply-icon-font)
          (add-hook 'after-setting-font-hook #'my/windows-apply-icon-font)))
      (let* ((spec (font-spec :family "Symbols Nerd Font Mono" :script 'symbol))
             (mapped (my/windows-apply-icon-font frame))
             (refresh (or DOTFILES_FONTS_CHANGED mapped (null (find-font spec)))))
        (when refresh
          (clear-font-cache)
          (when (fboundp 'doom/reload-font) (doom/reload-font))
          (redraw-display))
        (let* ((entity (find-font spec))
               (font (and entity (open-font entity))))
          (unless (and font
                       (seq-every-p
                        (lambda (char)
                          (let ((rendered (font-at 0 nil (propertize (string char) 'face
                                                                   '(:family "Symbols Nerd Font Mono")))))
                            (and (font-has-char-p font char)
                                 rendered (font-has-char-p rendered char))))
                        '(#xf15c #xf464 #xf0c13)))
            (error "Installed Doom icon font cannot render the required UI glyphs")))
        (list :gui t :icons t :refreshed refresh)))))
'@
    $expression = $expression.Replace('DOTFILES_FONTS_CHANGED', $(if ($Changed) { 't' } else { 'nil' }))
    $reply = Invoke-DotfilesDoomClient -ClientPath $runtime.Client -ServerFile $serverFile `
        -Expression $expression -TimeoutMilliseconds 30000
    if ($reply -notmatch ':gui nil|:icons t') { throw "Unexpected Doom font reconciliation result: $reply" }
    if ($reply -match ':refreshed t') {
        Write-Host 'Refreshed fonts in the existing Doom session; no restart needed.' -ForegroundColor Green
    }
}

$nerdBase = "https://github.com/ryanoasis/nerd-fonts/releases/download/$nerdFontsVersion"
Install-FontArchive -Name 'Symbols-Nerd-Font-Mono' -Families @('Symbols Nerd Font Mono') `
    -Url "$nerdBase/NerdFontsSymbolsOnly.zip" -FileNamePattern 'SymbolsNerdFontMono-Regular.ttf'
Install-FontArchive -Name 'Iosevka-NF' -Families @('Iosevka Nerd Font') -Url "$nerdBase/Iosevka.zip"
Install-FontArchive -Name 'FiraCode-NF' -Families @('FiraCode Nerd Font') -Url "$nerdBase/FiraCode.zip"
Install-FontArchive -Name 'CascadiaCode-NF' -Families @('CaskaydiaCove Nerd Font') -Url "$nerdBase/CascadiaCode.zip"
Install-FontArchive -Name 'VictorMono-NF' -Families @('VictorMono Nerd Font') -Url "$nerdBase/VictorMono.zip"
Install-FontArchive -Name 'Monaspace-NF' -Families @('MonaspiceNe Nerd Font', 'MonaspiceAr Nerd Font') -Url "$nerdBase/Monaspace.zip"
Install-FontArchive -Name 'MapleMono-NF' -Families @('Maple Mono NF') -Url "https://github.com/subframe7536/maple-font/releases/download/$mapleVersion/MapleMono-NF.zip"

$plexBase = 'https://github.com/IBM/plex/releases/download'
Install-FontArchive -Name 'IBMPlexMono' -Families @('IBM Plex Mono') -Url "$plexBase/%40ibm/plex-mono%401.1.0/ibm-plex-mono.zip"
Install-FontArchive -Name 'IBMPlexSans' -Families @('IBM Plex Sans') -Url "$plexBase/%40ibm/plex-sans%401.1.0/ibm-plex-sans.zip"
Install-FontArchive -Name 'Libron' -Families @('Libron') `
    -Url "https://github.com/nicoverbruggen/libron/releases/download/$libronVersion/Libron.zip"

foreach ($variant in @('Aile', 'Etoile')) {
    $family = "Iosevka $variant"
    if ($family -notin $installedFamilies) {
        Install-FontArchive -Name "Iosevka$variant" -Families @($family) -Url (Get-IosevkaAssetUrl -Variant $variant)
    }
}

Install-FontArchive -Name 'FiraSans' -Families @('Fira Sans') `
    -Url 'https://github.com/mozilla/Fira/archive/refs/tags/4.202.zip' -FileNamePattern 'FiraSans*.otf'

# Tell running apps about newly registered fonts.
if ($script:dotfilesFontsChanged) {
    $result = [IntPtr]::Zero
    [void][DotfilesFonts]::SendMessageTimeout([IntPtr]0xffff, 0x001D,
        [IntPtr]::Zero, [IntPtr]::Zero, 2, 1000, [ref]$result)
}
Update-DotfilesEmacsFontCache -Changed $script:dotfilesFontsChanged
