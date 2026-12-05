# Dotfiles

Cross-platform Doom Emacs configuration for macOS, Windows, and Linux (Bluefin/Fedora).

## Glove80 programming layout

[`config/glove80.json`](config/glove80.json) is a macOS layout for **Colemak
selected in the operating system**. Base letters send QWERTY keycodes. Import
the JSON into the [MoErgo Layout Editor](https://my.moergo.com/glove80), build
the firmware, and follow the editor's flashing instructions to apply it.
The installers do not apply keyboard firmware.

The outer left key directly below Esc (originally Grave/backtick) is sticky
Shift: tap and release, then press the key to shift. It uses the firmware's
default sticky-key timeout (ZMK defaults to one second). Grave/backtick remains
available on Symbols at physical P. The upper-left thumb remains dedicated
Symbols, and the right upper thumb remains ordinary Shift.

The thumb assignments are:

| Key | Tap | Hold |
| --- | --- | --- |
| Left upper Shift position | Symbols immediately while pressed | Symbols |
| Left Backspace | Backspace | Repeat deletion |
| Left thumb Tab | Tab | Numbers |
| Right Space | Space | Navigation |
| Right Enter | Enter | Command |
| Left Layer | Symbols immediately while pressed | Symbols |

Release a layer hold to return to Base. Within these three typing layers,
the thumb Backspace, Tab, and Space keys produce plain keypresses, so you can enter
complete expressions without activating another layer. The outer left Tab
remains a dedicated Tab. Backspace repeats normally; the right upper Shift
remains Shift. Enter uses tap/hold in Base and the typing layers: hold Enter
for Command, tap the left thumb Tab to cycle apps, then release Enter to choose.
Tap/hold uses the existing firmware defaults; try quick typing and corrections
before adjusting timing. Release typing-layer holds before using Magic,
because Navigation and Numbers have higher layer priority than Magic.

The five main columns on each hand are shown by physical position:

```text
                 Left hand           Right hand
Upper row      !  @  #  $  %         ^  &  *  ~  `
Home row       ;  [  (  {  <         >  }  )  ]  :
Lower row      \  /  -  =  +         _  "  '  ,  .
```

The outer key beside the upper-right row produces `|`; the outer key beside
the lower-left row produces `?`. Each symbol needs only Layer plus its key,
without an additional Shift press. Semicolon and colon intentionally send
P and Shift+P for standard host Colemak; switching the OS to QWERTY would
produce p and P instead.

Symbols replaces the factory Lower layer's navigation/numpad mappings while
retaining its media row. Other positions inherit Base, including digits,
arrows and modifiers. Magic and Factory are unchanged.

Navigation uses a J/K/L/semicolon arrow row on the four resting columns,
shown by physical QWERTY position:

```text
 Y           U             I             O           P
Line start  Word left   Word right    Line end     Page Up
 H           J             K             L           ;
Line end    Left          Down           Up        Right
 N           M             ,             .           /
Backspace Cmd+Backspace  Reserved       Delete     Page Down
```

U/I send Option+Left/Right. The macOS Doom configuration binds these Alt-arrow
events to backward/forward word, while preserving Command as Meta. Y/O
send Ctrl+A/E for line movement; Ctrl+E uses the physical K keycode because
the host applies Colemak. Doom retains its existing indentation/comment-aware
line commands. Physical F holds Shift to extend movement into a selection
in supporting contexts. P/slash give
Page Up/Down. N gives Backspace and period gives Delete, both repeatable when held.
M sends Command+Backspace: Meta+Backspace (backward word deletion) in Doom,
and deletion to line start in standard macOS text fields. H also provides line end,
using the same Ctrl+E binding as O. Comma is reserved for a future editing
command and currently disabled.

The left side of Navigation provides app and window controls, also labelled
by physical QWERTY position:

```text
       W                 E                 R
 Ctrl+Shift+Tab        Ctrl+Tab       Hold Ctrl+Option
 A                 S                 D                 F
Ctrl             Option          Reserved           Shift
```

While holding right-thumb Space, W/E switch tabs in apps supporting Ctrl+Tab.
Hold F with right-hand movement to select text. Hold R and use the right-hand
arrows for Rectangle window halves; R plus a tap of thumb Enter maximizes
with Rectangle's recommended shortcuts. D and V are reserved and disabled.
App switching uses the thumb Enter/Command and Tab keys instead of a
dedicated Navigation shortcut.
These are macOS shortcuts; Doom still interprets Command as Meta when the
OS does not intercept a shortcut. Rectangle settings are managed locally,
not installed by this repository.

The thumb Enter remains available. Reload Doom's configuration or restart Emacs after
updating the macOS bindings; no `doom sync` is needed.

Numbers uses standard number keycodes in a right-hand numpad:

```text
Physical positions      7  8  9             7  8  9
                     Y  U  I  O  P       /  4  5  6  *
                     H  J  K  L  ;       -  1  2  3  +
                     N  M  ,  .  /       0  —  0  .  .
```

The comma/less-than key gives 0 without Shift. M is reserved and disabled.
The outer right backslash and quote positions give equals and comma.
Keep host Colemak selected when reading these physical QWERTY labels.
Before relying on the layout, check `::`, `->`, `!=`, `&&`, `<=`, `>=`,
`[]`, `{}`, `()`, quotes, and Python underscores with the intended OS input
source, locally and through remote desktop where used. The JSON can be
checked locally, but firmware build and typing behavior need verification
in the editor and on the keyboard.

## Install

Installers are intended to be rerunnable, but some steps can download packages,
rebuild tools, or request elevation. Review the platform-specific behavior below.

### macOS / Linux

```bash
bash -c "$(curl -fsSL https://raw.githubusercontent.com/mateialexandru/dotfiles/main/install.sh)"
```

To install the editor/tooling baseline without LM Studio or the
optional local model set, append `-- --skip-llm`.
Missing Pyright is installed directly through npm; Ruff is installed through uv.
Working versions from either manager are checked and reused. Use
`--no-pyright-downloads` to require preprovisioned Pyright, or
`--no-uv-downloads` to require both tools beforehand (retained for compatibility),
or `--pyright-version VERSION` / `--ruff-version VERSION` to pin a missing tool.
Gnuplot is included in the normal Homebrew baseline.
The macOS/Linux installer also adds isolated Pipenv and nose-py3 commands for
Doom's optional Python integrations; uv projects continue to run their own
locked pytest with `uv run pytest`. `--no-uv-downloads` skips these optional
tool installs.
On macOS, the installer also installs Zig and Pandoc through Homebrew and a
checksum-pinned Symbola 10.24 font from Fedora's package archive into
`~/Library/Fonts`. Existing Symbola installations are reused.

Bootstraps prerequisites (Git, Curl, Unzip), clones the repo to `~/Source/dotfiles`, then installs Homebrew, Doom Emacs and its dependencies. Doom's official Ghostel module provides modern terminal emulation through `libghostty-vt`; macOS installation also provisions its pinned native module automatically. On macOS, the installer sets up `emacs-plus@31` as a daemon + `Emacs Client.app`. It also builds the `hack` worktree tool and the cross-platform `sys` operations CLI, installs the Docker CLI and Compose plugin without Docker Desktop or a local daemon (ADR-025), appends a `Host *.ts.net` SSH ControlMaster block to `~/.ssh/config` so TRAMP and the Emacs remote-terminal workflow reconnect fast to tailnet hosts (see ADR-011), and links `config/git/ignore` to `~/.config/git/ignore`. On macOS it installs the optional local LLM layer unless `--skip-llm` is supplied.

### Windows

Prerequisites: PowerShell 7.3+ (`winget install Microsoft.PowerShell`) and
Developer Mode enabled (for symlinks) or run as Administrator. Run the commands
below from `pwsh`, not Windows PowerShell 5.1.

```powershell
git clone https://github.com/mateialexandru/dotfiles C:\avd\dotfiles
cd C:\avd\dotfiles
.\install.ps1
```

A plain install provisions missing baseline tools, including Pyright, Ruff and
Gnuplot, without extra consent/version arguments. Gnuplot can request UAC elevation.
For preprovisioned environments, independently opt out with
`-AllowPyrightDownloads:$false`, `-AllowRuffDownloads:$false`, or
`-AllowGnuplotElevation:$false`; a missing tool then fails with remediation advice.
`-PyrightVersion`, `-RuffVersion` and `-GnuplotVersion` override new-install versions,
not working installations. These defaults are **not organizational approval**;
existing source restrictions, Defender blocks and Windows Python runtime policy
still apply. No fallback distribution or security bypass is attempted.
Pyright uses npm with the configured registry and existing Node runtime;
`-AllowUvDownloads` remains a compatibility alias for `-AllowPyrightDownloads`.

`install.ps1` reconciles missing or changed configuration and tools, preserving
unchanged generated files, links and shell registrations. Rust builds and Doom
sync use source/toolchain/output fingerprints in
`%LOCALAPPDATA%\dotfiles\install-state`; successful, unchanged runs are no-ops.
It does **not** check upstream Doom releases. Private layer hooks must likewise
be idempotent; download and elevation gates still apply.

Run **`sys doom upgrade`** explicitly for Doom and package updates. On Windows it
checks packages even when core is current, preserves package pins and detached
core revisions, and rejects dirty core source. Updates can take several minutes
and regenerate Doom's profile; unchanged installation does not.
Unattended Windows upgrades suppress the browser/confirmation prompts. Package
reconciliation permits safe branch checkouts and fast-forwards; dirty, conflicting,
unknown, or non-converging states stop with a diagnostic instead of discarding
changes or retrying indefinitely. Interactive upgrades retain their prompts.
The maintained gnuplot compatibility fix is applied to build copies before
compilation, leaving its upstream checkout clean for subsequent upgrades.

Run `sys check` afterwards to verify the environment.

PowerShell host profiles delegate to local files under
`%LOCALAPPDATA%\PowerShell\{5,7}\profile.ps1`, outside OneDrive. Rerun
`.\scripts\setup-profile.ps1` to repair a stub whose local target is missing;
existing local content is preserved, including with `-Force`.
For the PowerShell 7 Emacs helpers, dot-source `config\shell\doom.ps1` from
that local profile. Offline profile checks:
`pwsh -NoProfile -File scripts\test-setup-profile.ps1`.

Windows prerequisite installs preserve existing WinGet packages (`--no-upgrade`)
and existing npm tools. A missing native SDK is reinstalled even if an incomplete
SDK bundle is still registered; working SDKs are left alone.
Missing packages can still require machine-wide elevation;
WinGet catalog membership is not a substitute for organizational approval.
The same script detects the **OS architecture**, including from emulated PowerShell:

| Component | x64 Windows | ARM64 Windows |
| --- | --- | --- |
| WinGet tools | x64 | ARM64, except the explicit fallbacks below |
| Roslyn | `win-x64` | `win-arm64` |
| Emacs | UCRT64 GCC, native Lisp compilation/AOT | CLANGARM64 Clang, byte-compiled Lisp |

Fonts are architecture-neutral. Pandoc, ShellCheck, Graphviz, shfmt and
Gnuplot explicitly report their x64 fallback on ARM64; other unavailable native
installers fail. MSYS2's Bash/Unix runtime remains x64 on both systems (ADR-024).
Working installations are reused, **not automatically migrated or upgraded**.
Before removing an x64 package, verify and download its native replacement for
the installed version. Preserve shared runtimes and check for shadowing PATH entries.
An existing wrong-architecture Roslyn server requires
`.\scripts\install-roslyn-lsp.ps1 -Reinstall`.
The baseline installs neither Neovim nor mandatory Ctags; navigation uses LSP,
with existing TAGS files and the optional Ctags configuration still supported.

Windows Python provisioning is owned by `scripts\install-python-runtime.ps1`.
It reuses stable, native 64-bit CPython 3.12+ with a valid Python Software
Foundation publisher signature. When missing, the full installer provisions the
official Python Install Manager through its documented Microsoft Store product,
then installs standard Python 3.13 from the signed python.org feed.
Existing suitable runtimes are not upgraded or replaced. Astral's `astral-sh.uv`
WinGet package supplies uv/uvx in current-user scope for new installations.
The portable package needs no elevation, though missing runtime dependencies
can still require it. Existing working WinGet installations are reused in either
scope; shadowing custom installations fail explicitly. If a broken machine-scoped
copy takes precedence, have its owner repair it or explicitly migrate through
WinGet: install `astral-sh.uv` with `--scope user`, then remove the stale
`--scope machine` installation with administrator consent. Do not change file
permissions or bypass a protection block. Verify both `uv --version` and
`uvx --version` before rerunning setup.
Normal shells and Emacs terminals use system CPython (or an explicitly activated
project venv), not the MSYS2 Python used to build Emacs. Runtime launchers keep
the compiler's `bin` last on PATH so its DLLs and native compiler remain available
without taking precedence over normal tools. The inherited Windows DLL search
directory keeps Emacs libraries ahead of incompatible DLLs
from other tools, without copying files. Explicit builds and raw diagnostic
overrides may put the compiler first.
Setup adds the verified Python directory to the front of the current user's PATH.
Python and uv discovery probes have a deadline and return loader errors rather
than opening missing-DLL dialogs. They do not pin `UV_PYTHON` or override project
version requests. Stale machine-wide PATH entries require an explicit elevated repair;
the installer does not delete or relocate existing Python files.
uv still owns project environments and dependency resolution, but Windows setup
persists `UV_PYTHON_DOWNLOADS=never` and `UV_PYTHON_PREFERENCE=only-system` so missing
Python versions fail instead of silently downloading another distribution.
Open a new terminal after setup. Run the bootstrap by itself with
`.\scripts\install-python-runtime.ps1 -AllowDownloads`, or use `-Check` for
read-only verification. `-PythonSeries 3.14` changes the series provisioned
**only when no suitable runtime exists**; upgrades remain explicit.

Keep dependencies isolated rather than installing into system/build Python or
auto-activating a shared device venv. Use `uv add` / `uv run` for a project, or
PEP 723 metadata for a standalone script. For a one-off script dependency:

```powershell
uv run --isolated --with todoist-api-python .\scripts\todoist-sync.py
```

Run from the checkout containing that script. `--with` provides the dependency
in a uv-managed environment backed by installed Python, without changing the
base interpreter. Prefer declaring recurring dependencies in project or script
metadata instead of having scripts run `pip install` themselves.
Other installer stages can still rebuild or provision tools; this is not an
offline or universally non-admin operation.
An existing BurntToast notification module is reused. If it is missing, Windows
provisioning explicitly selects configured, trusted NuGet module feeds (in
PSResourceGet priority order), excluding container registries. It does not add
PSGallery, change repository trust, or fall back to another source after a
download failure. Feed failures remain fatal rather than silently dropping
notification support.

Windows installation also reconciles Microsoft's **Cascadia Code NF** for Windows
Terminal from a checksum-pinned upstream archive. This is a different family from
**CaskaydiaCove NF** supplied by Nerd Fonts. Missing regular, bold, italic, and
bold-italic faces are installed for the current user; existing files with missing
or stale registration are repaired without downloading them again. Unchanged
runs are no-ops, and Terminal settings are not modified. Reopen Terminal after
installation if it was already running. `sys check` verifies the exact family.

The Doom font presets are installed for the current user from their upstream
font archives; only matching font files are extracted, and fonts already
available on the machine are reused. macOS uses
Homebrew font casks, and Linux installs the same preset families under
`~/.local/share/fonts`.
Windows installation also repairs missing Inter registry entries and activates
existing font files without downloading them again. `sys check` verifies that
Windows can enumerate Inter, the default JetBrains Mono Nerd Font, and
**Symbols Nerd Font Mono**, the separate font used by Doom's dashboard and UI
icons. A patched coding font alone does not satisfy the icon-font dependency.
The installer refreshes a running Doom session only when fonts changed or its
icon font/mapping needs repair; unchanged runs leave its font cache alone.
Windows maps Nerd Font private-use characters explicitly with Unicode encoding,
including supplementary-plane icons, instead of relying on ASCII font fallback.
The `prose-libron` Fontaine preset pairs JetBrains Mono for code with
[Libron](https://github.com/nicoverbruggen/libron/releases) for Org and Markdown
body text. The installers add Libron for the current user; select the preset
with `SPC t F`. It does not change the default coding font.

The Windows installer repairs PATH for an existing standard LLVM installation,
and Doom setup runs synchronously with checked exit codes without appending to
the public Emacs configuration. Bash language server is not required on Windows.
Managed Windows commands always use the dotfiles-built Emacs, not a system
installation. The existing installer builds or reuses it; source/bootstrap pins
and architecture-specific feature options live in `scripts\build-emacs-windows.ps1`.

```powershell
.\scripts\build-emacs-windows.ps1       # build or reuse; optional -Jobs 4 / -Rebuild
.\scripts\setup-doom.ps1                # change-tracked Doom install/sync and launch integration
.\scripts\test-build-emacs-windows.ps1 -Doom  # separate Doom/Ghostel/GUI smoke check
```

Builds, logs and `accepted.json` live under ignored `.build\emacs\`. Changed build
inputs produce a new candidate; changed tests only revalidate. Failed checks keep
the accepted editor, and completed candidates can retry validation without
recompiling. ARM64 portability inputs and bootstrap downloads are hash-pinned;
the shared checkout stays clean and pacman signatures remain enabled. Later
toolchain updates require `-UpdateTools` with Emacs stopped. Build reports record
architecture, source inputs and native-compilation policy; see ADR-024 for the
build/cache contract. Building does not install or synchronize Doom.

The matching toolchain supplies runtime DLLs; x64 also needs its native compiler.
The launcher sets its environment per invocation, never globally. It uses the last
accepted build even after build inputs change. Doom's environment snapshot excludes PATH
and compiler selection. For a daemon restart, save and quit normally, then:

```powershell
.\scripts\emacs-windows.ps1 -DoomClient
```

Plain `emacs` and `emacs <files-or-folders>` reuse the Doom daemon and its frame.
Windows installs stable native `emacs`, `runemacs`, `emacsclient`, and
`emacsclientw` frontends alongside `doom-launcher`; all share one activation
policy. PowerShell, Nushell, external editor settings and desktop registrations
use them. Current-user Windows App Paths also routes Run-dialog/ShellExecute
lookups to those frontends; the installer saves `EDITOR`/`VISUAL` for new processes.
Ordinary opens use the accepted client and start Doom under its singleton
lock only if absent. Evaluation (`emacsclient -e ...`, also `emacs --eval ...`) and
explicit server selections connect only; they never start a daemon. Client frame,
terminal and waiting flags remain available (`emacsclient -c`, `-t`, `-n`).
Explicit `-q`/`-Q`, `--no-init-file`, `--quick`, batch/script and editor help/version
requests use the accepted standalone runtime. Other startup-only flags fail with
guidance rather than silently starting another editor; use `sys restart` for a
managed restart. Client alternate-editor overrides are rejected.
The PowerShell script takes `-EmacsArguments` to avoid parameter binding; its
public entry point uses the same native policy. Low-level runtime functions remain
available for builders and explicit diagnostics. This does not block deliberate
absolute-path invocation of a raw executable.
Regressions: `.\scripts\test-build-emacs-windows.ps1` and
`.\scripts\test-doom-desktop-launcher.ps1` (after `cargo build` in `tools\doom-launcher`).

Setup registers current-user **Doom Emacs** Start menu and **Send to** shortcuts,
**Open with** entries, and file/folder/background context actions with the Emacs
icon. It keeps one generic current-user Start menu entry, **Doom Emacs**, retiring
stock Emacs launch shortcuts and redirecting existing stock Desktop, Send to and
taskbar links to the same approved path. Explicit `-q`/`-Q` (or `--no-init-file`/
`--quick`) shortcuts are intentional exceptions and are left alone. Stock Emacs
installations are not uninstalled. PowerShell `emacs -q` and `runemacs -q` use the
accepted build without Doom; ordinary opens reuse Doom. File defaults are unchanged.
The installer builds dependency-free console/GUI frontends sharing one native
implementation. Their fixed paths, a fixed installed ICO, and an atomically
updated runtime manifest keep registered entry points stable across accepted-build
upgrades. Warm launches do not start PowerShell. Cold startup invokes the locked
bootstrap without a console and waits for Doom; that bootstrap never opens an
extra frame. Startup diagnostics go to a per-launch log beside the server file,
not inherited output pipes that keep the launcher alive for the daemon's lifetime.
Taskbar relaunch uses the same stable GUI frontend.
Managed shortcuts, existing **Doom Emacs** taskbar pins (including renamed pins),
and graphical frames share the `Dotfiles.DoomEmacs` application identity. Each frame explicitly loads
the installed Emacs icon. Setup also reconciles the shell's icon and relaunch
properties on shortcuts and already-running frames, and notifies Explorer when
a managed link changes. Existing link files are updated in place after preparing
a complete unpinned sibling. Replacing/renaming a pinned `.lnk` can make Windows
track its deleted safe-save temporary file instead, so file identity is preserved.
Merely matching application IDs is not enough to repair
a blank taskbar icon. Setup reconciles managed shortcut files without restarting
Explorer or changing unrelated pins. Windows can retain an older pin's
cached identity until the shell is refreshed, even after its shortcut is repaired.
For that migration or a blank pinned icon, run `.\install.ps1 -RefreshTaskbar`.
It recognizes renamed pins by application identity and reloads the current user's
Explorer shell even when shortcut metadata is correct but its displayed icon is
stale. This briefly resets the taskbar and can close Explorer folder windows.
Emacs remains running. Repeating the same command with a current pin does not
restart Explorer: a successful refresh records the managed pin configuration and
shell process. An uninspectable taskbar is not reported as healthy.
**Pinning and taskbar position belong to you.** Setup does not create, remove, or
reorder pins, and an unpinned Doom is a valid installation. Open any managed Doom
entry point and pin it whenever you want: its application identity, icon and
relaunch command stay consistent with the other managed entry points. Setup
snapshots persistent pin membership/order around shortcut reconciliation and
explicit Explorer refresh, preserving your choices. It never rewrites the binary
Taskband registry or unpins/re-pins an app to refresh its metadata.
After all tooling and configuration steps succeed, the full
installer notifies with a ten-second countdown, saves file-backed buffers,
restarts the managed Doom daemon, and opens its client window.
First-time setup starts the daemon when no managed server file exists. A failed
save or an existing unreachable server aborts rather than risking a second daemon.
Restart uses the existing `sys restart` implementation and singleton launcher;
non-file buffers and running jobs are not preserved. An interactive desktop is
required for the client window, but no taskbar input is attempted.
Icon-cache repair remains the explicit `-RefreshTaskbar` operation.
Closing the last client leaves the daemon running; a standalone GUI
server can also be reused without becoming a daemon. Busy/starting servers get a
two-minute readiness timeout rather than a second daemon; startup errors show a dialog.

Before successful final restart/client activation, setup starts no editor session.
Nothing starts at sign-in, and no Desktop shortcut is created.
Accepting a later build refreshes managed entries. Explicit client server arguments
and `EMACS_SERVER_FILE` take precedence. Explorer actions live in the classic menu
(Windows 11: **Show more options** or Shift+F10); Send to is not Windows Share.
These entries are reconciled by every `.\install.ps1` run; no separate repair is required.

Windows also provisions Graphviz and shfmt through WinGet. Existing working tools
and Emacs are preserved rather than replaced. Docker formatting is not a Windows
installation requirement; enabling the Docker module does not install a formatter.
On macOS, `install.sh` provides Pandoc for Markdown compilation. `SPC m p`
previews through EWW inside Emacs; Pandoc ignores raw HTML in the Markdown
source, and EWW does not execute JavaScript. Doom's `+grip` flag stays off.
On Windows and Linux, browser preview and the stock HTML compiler remain
disabled; ordinary Markdown editing is unchanged. Doctor reports the missing
compiler there as an intentional warning. There is no dotfiles-owned renderer
or HTTP server. Track [Doom modules PR #110](https://github.com/doomemacs/modules/pull/110);
once it lands in the Doom version used here, recheck `sys doom doctor` and
remove the expected-warning note.

On Windows, local builds use standard Emacs compilation because the pinned
Ghostel compilation backend requires `/bin/sh` and Unix PTYs. The workaround
lives in `config/doom/config-windows.el`; Ghostel terminals, comint integration
and remote compilation routing remain unchanged. No private layer is required.

The same public Windows config discovers Git Bash beside Git (including
nonstandard installation paths), bypasses Windows Store executable aliases,
and selects direct Git/search-tool paths. Initial local Git discovery waits
until a buffer is visible and Emacs has been idle for 0.5 seconds; remote files,
symlinks, and other VC backends retain normal behavior. Autosave retains idle
and focus-loss saves without saving on every buffer switch.
Fonts prefer HarfBuzz with GDI as fallback. Customize
`my/windows-font-backends` and run `M-x my/windows-apply-font-backends` to change
that preference. Ghostel's native module uses the shared Doom data directory,
not a private-layer cache override.

Doctor treats missing Defender exclusions as an advisory, not a broken install.
Missing or hidden exclusions do not establish that Defender is causing a delay.
First distinguish client startup from first-use major-mode/LSP and project hooks.
An authorized elevated Defender performance recording can attribute scanning
cost without disabling protection:

```powershell
New-MpPerformanceRecording -RecordTo "$env:TEMP\emacs-defender.etl" -Seconds 30
# Reproduce the slow file opens during the recording, then inspect:
Get-MpPerformanceReport -Path "$env:TEMP\emacs-defender.etl" -TopFiles 10 -TopProcesses 5
```

The advisory prints a copy-pasteable command using the current checkout's path.
Open **PowerShell 7 as Administrator**, inspect existing entries with
`(Get-MpPreference -ErrorAction Stop).ExclusionPath`, and, only with organizational
approval, run `& .\scripts\setup-doom.ps1 -AddDefenderExclusions` from this checkout.
That switch only configures exclusions for the active Emacs installation and Doom
runtime (including its symlink target); it does not run full setup. Existing
exclusions are preserved, and rejected changes stop with an error. Rerun `sys check`
afterwards. Policy can hide exclusions even from administrators; if visibility or
changes are blocked, ask IT to verify/configure the listed paths. This does not
change network protection.

Windows health checks and the Doom wrapper refresh the child process PATH from
the current user/machine settings while preserving process-only entries. They
restore the caller's PATH and never change persistent PATH settings. This avoids
reporting newly installed tools as missing from a terminal opened before installation.
The Doom wrapper detects actual console redirection rather than treating terminal
input as a pipe, preventing setup from waiting indefinitely for an input EOF.
If first-time Doom setup was interrupted, retry
`.\scripts\invoke-doom.ps1 -Command install -Force` before rerunning `.\install.ps1`
to finish initialization even when a partial runtime directory already exists.

Doom Doctor uses upstream diagnostics without warning rewriting or advice.
Some checks target optional or Unix-oriented tools; `scripts\doctor.ps1` verifies
the Windows toolchain. `config/doom/cli.el` only keeps runtime-specific
environment values out of Doom's snapshot.

Gnuplot is included by default. Its WinGet installer declares machine scope and
can request elevation. To install just that tool, using the catalog default:

```powershell
.\scripts\install-gnuplot.ps1 -AllowElevation
```

The helper preserves an existing working Gnuplot, repairs its standard Windows
installation's PATH entry if needed, and stops on cancellation. An optional
`-Version '6.0 patchlevel 4'` selects that exact catalog version. Permission flags express
local consent, not an IT-policy exemption.

Working Pyright and Ruff installations are reused regardless of package manager.
`scripts/install-python-tools.ps1` checks their versions without forcing uv
ownership. Full installation enables their existing download routes by default;
standalone helpers still require the appropriate download flag. Both `uv` and
`uvx` must meet the reviewed security baseline, currently 0.13.4. Provisioning
can retire stale `~\.local\bin` copies only when a patched WinGet pair already
exists, preserving each old executable under
`%LOCALAPPDATA%\dotfiles\retired-tools` for rollback. Custom installations are
never moved automatically. Doctor reports unsafe selected versions as failures.

On Windows, new Ruff installations delegate to `astral-sh.ruff` in WinGet,
including WinGet's architecture selection and artifact verification. The
pinned catalog version is 0.17.6; already-working installations are preserved
without forced reinstalls or downgrades.
Approve the distribution under your organizational policy first:

```powershell
.\scripts\install-ruff-windows.ps1 -AllowDownloads
# Optional version override for a missing tool in the full installation:
.\install.ps1 -RuffVersion '0.17.6'
```

The helper reuses existing working Ruff versions, repairs PATH without duplicate
entries, and does not change PowerShell execution policy. Missing versions or
failed/cancelled WinGet operations stop explicitly; there is no alternate
download source, installer execution, or local checksum manifest.

Ghostel uses Doom's package pin and the upstream module installer. A missing
module asks before downloading or building; dotfiles does not intercept native
module loading. Pi's web-search extension is pinned in the shared settings.
Flymake and TRAMP use upstream code without local security backports; the pinned
Windows source build verifies the reviewed fixes are present upstream.

Missing Pyright uses npm's default release selection on every platform;
`-PyrightVersion <exact-version>` (Windows) or `--pyright-version VERSION` (Unix)
overrides it when needed. Existing working Pyright installations, including uv
installations, are preserved. Ruff retains its reviewed Windows catalog pin above.
Never retry a Defender-blocked source or switch sources to evade policy;
use a separately approved distribution or seek organizational guidance.
uv continues to manage project environments independently of npm-managed Pyright.

Windows setup installs the native .NET 10 LTS SDK for current tooling, including
CSharpier. Existing SDKs and runtimes remain installed for projects that need
them; existing global CSharpier installations are preserved.

Offline installer-policy checks:
`pwsh -NoProfile -File scripts\test-install-tool-policy.ps1`.
Offline repeat-run checks (including 1,000 unchanged operations):
`pwsh -NoProfile -File scripts\test-install-state.ps1`.
Offline font-archive checks:
`pwsh -NoProfile -File scripts\test-install-fonts-windows.ps1`.
Offline Windows Terminal font reconciliation checks:
`pwsh -NoProfile -File scripts\test-terminal-font.ps1`.
Offline Ruff package-manager delegation checks:
`pwsh -NoProfile -File scripts\test-install-ruff-windows.ps1`.
Offline Windows Ghostel compilation checks:
`emacs -Q --batch -l scripts\test-windows-ghostel.el -f ert-run-tests-batch-and-exit`.
Offline uv selection checks:
`pwsh -NoProfile -File scripts\test-uv-security.ps1`.

## EPUB ebooks in Emacs

On macOS, open an `.epub` file in Doom to read it with EMuReader. It renders
the book through MuPDF, including its styling and images. In the EPUB reading
keymap, `SPC` scrolls forward (and advances at the end of a page), `S-SPC`
scrolls back, and `q` closes the reader. Use `\` for Doom's usual leader
commands while reading. In Evil normal state, `j`/`k` also scroll, `l`/`h`
move between pages, and `o` toggles the outline. In the outline, `j`/`k` move
between entries, `RET` visits one, and `o` or `q` closes it. `W` fits the page
to the window width; `+`/`-` adjust zoom. EPUB pages refit after a frame resize,
and the renderer works on the visible page before its immediate neighbors.
Automatic file reloading is off for EPUBs so rebuilding a book cannot stall
the reader; use `M-x revert-buffer` to reload an updated file. The macOS
installer provides GCC, GNU Make, and MuPDF before `doom sync` builds the
native module. Run
`doom sync` and restart Emacs after updating Doom packages.
MuPDF can misrender fixed-width EPUB tables and MathML. For books you build,
use flexible table cells and SVG math in a reader-specific edition; keep
Calibre as a visual reference for complex pages.

EMuReader is the only configured EPUB reader; Nov is not installed as a fallback.
Linux and Windows currently have no managed in-Emacs EPUB reader because their
EMuReader native-module dependencies are not provisioned. Use an external EPUB
reader on those platforms rather than relying on an unbuilt native module.


## In-buffer completion

Emacs 31.1 and newer use Hermit for the completion popup. Use `C-n`/`C-p` to
select, `RET` to insert, and `C-g` to dismiss before using snippet `TAB`.
`M-h` shows candidate documentation when the completion source provides it.
On older Emacs versions, use built-in completion at point.

## C++ header comments in Emacs

In a C++ header (`.h` or `.hpp`), type `docclass` or `docmethod` above a
declaration and press `TAB` to expand a Doxygen-style comment. Press `TAB` to
move through the fields.
Use `SPC i s` to insert a snippet explicitly.
For methods with no parameters or no return value, remove the unused `@param`
or `@return` line. These use Doom's existing snippet support; no `doom sync` is
needed. Restart Emacs or reload snippets to see newly added templates.
With clangd running, Eldoc shows declaration comments in the echo area while
you move over C++ symbols. Press `SPC c k` to open the full documentation on
demand. lsp-ui documentation popups are disabled in all languages.

## CMake projects in Emacs

New `CMakeLists.txt` files opened in Doom start with a minimal CMake project
template. Edit the project name and language with `TAB`, then add targets below.
Use `SPC p g` to configure into `build/`, then `SPC p c` to build. The template
only applies to new, empty files; existing CMake files are left alone.
Use `SPC p t` to run registered tests. Failed CTest tests show their captured
output in the compilation buffer. Build after source changes before running tests;
CTest's `test` target does not normally rebuild test executables.
Keep `build/` in the project's `.gitignore` so generated files stay out of Doom's
`SPC SPC` project-file picker. On macOS and Linux, the picker refreshes from the
project instead of reusing a persistent file list; on other platforms, use
`M-x projectile-invalidate-cache` after creating files outside Emacs if needed.

## PowerShell scripts in Emacs

The `sh +powershell` module supplies classic `powershell-mode` for `.ps1`,
`.psm1`, and `.psd1` files. Run `doom sync` after enabling the module.
`SPC s i` includes literal Pester `Describe`, `Context`, and `It` names alongside
the normal function outline. Comments and example strings are excluded.

PowerShell tools are explicit, not started on file visits:

| Key | Action |
|-----|--------|
| `SPC m l` | Start PowerShell LSP for this script tree |
| `SPC m t t` | Run this saved `.Tests.ps1` file, or choose one |
| `SPC m t r` | Repeat the last Pester run |
| `SPC m t o` | Show retained test output |

LSP reuses PowerShell Editor Services installed by lsp-mode or VS Code; it does
not download a server automatically. Set
`my/powershell-editor-services-directory` to a modules directory containing
`PowerShellEditorServices` for another installation. The nearest `Scripts`
directory is the workspace root when present, keeping sibling scripts together
without indexing the surrounding C++ checkout. Recursive LSP file watching is
disabled specifically for PowerShell; other language servers are unchanged.
Open documents still synchronize normally. After external edits to closed
scripts, use `M-x lsp-workspace-restart` if results are stale. Existing `gd`,
`gD`, and code action commands use LSP after it starts. Formatting remains manual.
`gd` does not fall back to `dumb-jump` or scan the surrounding repository when
PSES cannot find a definition; explicit project search remains available.
The installed Pester module is included as a narrow library root so its
assertions and mocking helpers are navigable through PSES's own parser/cache.
No module is imported or executed for navigation. Customize
`my/powershell-navigation-modules` for other installed modules or
`my/powershell-library-directories` for explicit local libraries, then restart
the PowerShell workspace. Library roots do not become project-picker entries.
Single-definition jumps reuse the originating server in library source buffers;
only explicit dependency libraries outside the script tree open read-only.
Your own project helpers outside `Scripts` remain editable, and no extra PSES
process is needed.
Source and library buffers retain the originating script root across server
restarts, rather than prompting to import the installed module as a project.

Tests run in standard asynchronous compilation buffers, retaining output and
returning a nonzero exit status on failures or when no tests execute. The runner
uses the installed Pester version rather than upgrading legacy suites. Set
`my/powershell-test-executable` if a suite needs a particular PowerShell host.
Tests read files from disk; save edited scripts first. Unsaved test files are
rejected, including on rerun. Running tests never auto-saves unrelated buffers.
Test execution and LSP startup are independent, and Ghostel remains the terminal.

## Python projects in Emacs

Press `SPC p n` from any buffer. Choose **Python app** (the default, with a
straightforward `main.py`), **Python CLI package** (an installable command), or
**Python library**, then enter a project directory. The directory prompt starts
beside the current project. Emacs runs `uv init`, adds pytest and Ruff as project
development dependencies, and creates `.venv` and `uv.lock`. When setup finishes,
it switches to the new project workspace and opens `main.py` for an app or the
generated package source for a CLI package or library.

Afterward, use `SPC m t a` for project tests. From a terminal in the project,
use `uv run main.py` for a simple app, `uv run <project-name>` for a CLI package,
`uv add <package>` for runtime dependencies, and `uv run ruff check .` for
linting. `SPC c c` runs the current Python file, which is most useful for
standalone scripts and simple apps. Doom activates
the project's environment when a Python file opens and uses Pyright for
completion and types.
Function signatures appear in a small popup while typing calls; press
`C-S-SPC` inside a call to request one again after moving the cursor.

In a Python buffer, `SPC e` sends the current line to the project REPL, or
the selected region when one is active. `SPC E` evaluates the enclosing
function or class, including its decorators. The first evaluation starts the
project REPL and immediately sends the requested code. Visual `SPC e`,
`SPC m e`, and insert-mode `C-c e` use the same line-or-region behavior;
`SPC m b` evaluates the whole buffer, and `SPC m r` opens the project REPL.
These commands leave `.` available for repeating edits and use the
same interactive REPL, so definitions and variables remain available there;
short output appears inline, with longer output in a popup. For long-running
code, use `SPC c s` to send it to the REPL without waiting for inline output.
The infrequent uv adoption commands remain available through `M-x`.

For creation, `SPC m n` in a Python buffer opens the **new** menu:
`f` opens a Python file (adding `.py` and creating parent folders), `c` inserts
a class with an initializer, `t` opens a test file (defaulting to
`tests/test_<current-file>.py`), and `T` inserts a test at point. New empty test
files receive a test skeleton; existing files are left intact. Templates use
editable snippet fields and enter insert mode automatically: type the name,
then press `TAB` to move into the body. Save normally when ready.
With no completion menu, snippet `TAB`/`Shift-TAB` move forward/backward.
Run the test at point with `SPC m t t`, its file with `SPC m t f`, or all tests
with `SPC m t a`. A skeleton's `pass` is a placeholder: add assertions before
treating a passing test as evidence.
The Python test commands use standard Emacs compilation buffers, with pytest's
native named results, short tracebacks, and count. No custom headers or output
filters are used. Results appear in a top Doom popup (one quarter of the frame)
without taking focus. They remain visible until dismissed; test buffers opt out
of compilation auto-close and automatic error jumps. Normal-mode `q` dismisses;
`SPC ~` or Ctrl + backtick hides/restores popups, and `C-~` raises a popup into a
regular window. `SPC w w` cycles windows. Use `SPC m t r` to repeat from code;
`M-x recompile` also repeats in the results buffer. Dismissing preserves the
report and does not stop a running test process.
`SPC m t o` explicitly reopens and focuses the current project's retained
test report, including after its window has closed.

Use `SPC m t s` to switch between an implementation and its test. If the test
is missing, a path prompt suggests `tests/test_<module>.py`; accept or edit it
to open a new test skeleton. Save the buffer normally.
The path prompt edits the suggested path literally, with the cursor at the
end; Enter accepts that exact text. Empty paths and bare `.py` names are rejected.
Package subdirectories are mirrored under `tests/`, with a leading `src/` removed. Paths are derived
fresh on every toggle; no file-pair cache is used. Keep the suggested naming
for automatic navigation in both directions. Existing test content is preserved.
New test skeletons prefill the source module in `from <module> import Name`;
edit the imported name, then press `TAB` to name the test and again for its
body. Package paths become dotted imports, with a leading `src/` removed.
Projectile's standard `projectile-toggle-between-implementation-and-test`
command uses this same workflow in Python buffers, including when invoked
through `M-x` or Projectile's menu. Other languages keep Projectile's behavior.

## System operations

The installers build one native command for routine operations on every platform:

```text
sys install
sys update
sys check
sys status
sys status <provider>
sys check <provider>
sys doom sync
sys doom doctor
sys doom upgrade
```

`install` converges the machine on this checkout, `update` upgrades the package and
tool ecosystems already under management, and `check` validates the complete setup.
Doom's narrower operations live under `sys doom`. `sys update` deliberately does not
pull this repository; choosing and integrating Git changes remains explicit.
`sys doom upgrade` updates only Doom and its packages, without upgrading system
tools or replacing the selected custom Emacs build.

Private overlays can register read-only status/check providers without adding
private code to this repository. Link a directory under
`~/.config/sys/providers.d/<name>` containing `status.ps1` and `check.ps1` on
Windows, or `status.sh` and `check.sh` on Unix. Names use ASCII letters, digits,
hyphens or underscores. Providers inherit output, receive no arguments/input,
and must not install, start services, or change configuration. Exit zero for
healthy/advisory states and nonzero for failures. `sys status` runs all registered
providers; `sys check` runs the platform baseline and every provider, retaining
failures without suppressing later results. Selecting a provider skips the baseline.
An absent provider registry is valid; broken registrations fail explicitly.
`SYS_CONFIG_DIR` overrides `~/.config/sys`. Each provider has a 15-second deadline
(`SYS_PROVIDER_TIMEOUT_SECONDS`, 1-300); providers must bound their own I/O and
must not leave subprocesses behind. Only register trusted local scripts.

`sys restart` notifies you, waits 10 seconds, saves modified file-backed buffers,
then restarts Emacs and reconnects a GUI frame. Use `sys restart 30` for more
time or `sys restart 0` for no countdown. Windows accepts 0-3600 seconds and uses
BurntToast (installed by prerequisites); Ctrl+C during the countdown cancels.
On Windows it identifies the managed daemon through its server file, stops only
that PID, and uses the accepted source build and matching clients. A failed save
aborts before shutdown; shutdown gets 10 seconds before that PID is force-stopped.
Non-file buffers and running tasks do not survive restart. The daemon must be
reachable to identify it safely; an unreachable daemon fails without guessing
which process to kill. On macOS it closes every Emacs process and restarts the
launchd service; save standalone-window edits before the countdown ends.
Linux restart is not supported. `sys llm` remains macOS-only.
Set `SYS_DOTFILES_DIR` only when the
checkout does not live at the conventional `~/Source/dotfiles` location.

## Trying Nushell

Nushell is installed and configured as a parallel interactive shell. Nothing changes the
login shell, terminal default, `.zshrc`, or existing Bash/PowerShell scripts. Start it
when wanted:

```text
nu
```

The public configuration supplies the same editor variables, user-tool paths, aliases,
zoxide, and fzf integration. It is linked through Nu's user autoload directory, leaving
an existing `config.nu` untouched. See `docs/decisions/020-nushell-parallel.md`.

## Pi coding agent

Pi is installed on every platform with portable defaults and the ChatGPT subscription
provider selected by default:

```text
pi
/login openai-codex    authorize ChatGPT Plus/Pro once
/model                 choose a model
```

The installer also installs provider-native web search and composes `config/pi/`
with optional `pi/` fragments from each activated private layer. Web search
reuses the selected supported model provider, so it needs no
separate search credential. A layer may add model providers,
narrow the visible model list, append private agent context, or run a
platform-specific setup hook. Runtime credentials, sessions, and trust decisions
stay in `~/.pi/agent/` and are never stored here.

Pi has no tool sandbox: an approved `bash` or PowerShell tool call runs with the user's
permissions. Project-local configuration therefore uses the `ask` trust policy.

`SPC o p` opens the project agent in Ghostel (`SPC o P` adds an initial prompt).
Pi is the default. Private Doom layers may select another CLI through
`my/project-agent-command`, `my/project-agent-name`, and
`my/project-agent-prompt-flag`, without changing the terminal `pi` command.

## Repository worktrees

`hack` lazily indexes existing repositories beneath `~/Source` and creates isolated task
checkouts from the latest remote base branch:

```text
hack product/fix-login
hack repos --refresh
hack list
hack remove product/fix-login
```

Each spawn fetches first and starts a new task at `origin/develop` when that branch
exists, otherwise at the remote default branch. An existing remote task branch is
resumed. Hack only manages Git state; opening the worktree in Emacs or delegating work
happens separately. Existing local task branches are reused without resetting them
to the remote, preserving unpushed commits. Use local `git config hack.baseBranch BRANCH` for a repository whose
base is not inferred correctly. A private layer can set `HACK_SOURCE_ROOTS` to add more
checkout roots without exposing their paths here. Normal commands read
`~/.cache/hack/repos`; an unknown name triggers one filesystem-only refresh, so Windows
does not pay for a directory walk or a series of Git processes on every invocation.

## Editor and session skills on Windows

The Windows installer installs shared `/emacs` and `/launch` skills for Copilot
and Claude, and records the public checkout in `DOOM_DOTFILES_DIR`.
Run `.\scripts\install-skills.ps1 -Force` to refresh installed copies after
reviewing local edits, or `-Check` for read-only hash verification.

`/emacs` uses `scripts\open-in-emacs.ps1` for file/line navigation, saved patches,
and Magit status, staged, unstaged or revision-range views in the existing daemon.
It preserves unsaved buffers and creates a client frame only when no GUI exists;
it never starts a daemon, saves files or changes Git state.

`/launch` opens an existing directory or `repo/task` under `HACK_WORKTREE_ROOT`
(default `~/worktree`). `scripts\launch-session.ps1` starts a new PowerShell
session with `copilot`, or `claude` when invoked from Claude Code. Explicit
`-Command` and `-CommandArguments` support other installed tools. No permission
bypass, organization or MCP arguments are added by default. Launching does not
create worktrees or modify branches.

Private setup may set `DOTFILES_LAUNCHER` to its own launcher script. The skill
delegates the requested argument unchanged to that override, which owns private
aliases, repository context and optional agent arguments. Missing overrides fail
explicitly. Keep those settings and paths outside this public repository.

## Docker in Emacs

The installer provides the Docker CLI and Compose plugin, but deliberately does
not install Docker Desktop or a local daemon. Configure local or SSH-backed
contexts outside this public repository, then use Doom's `SPC o D` Docker
dashboard to inspect the selected engine. The installer preserves existing
contexts and Docker client credentials when reconciling Compose plugin discovery.

## Remote files in Emacs

For `/ssh:` paths, OpenSSH gets two seconds for the TCP connection and initial
handshake. TRAMP also sets a two-second login timeout, excluding time spent at a
password prompt. Press `C-g` to interrupt a pending remote file operation. If
an established connection has gone stale, use
`M-x tramp-cleanup-this-connection` from a buffer on that host before retrying.

Remote workflows live under the mnemonic `SPC o h` (host) prefix: `f` opens the
host's home through TRAMP/Dired and `t` opens a persistent tmux session. The tmux
command is batteries-included: when no remote binary exists, it first offers to
install tmux with the host's supported package manager inside Ghostel, where an
interactive `sudo` prompt remains visible. After that process exits, Emacs verifies
that `tmux -V` succeeds, copies the shared config, and only then presents existing
sessions as completion candidates; typing a new name creates it. The verified
session reuses the provisioning terminal buffer. Attachments advertise the portable
`xterm-256color` terminal, so remote hosts do not need Ghostty's terminfo entry; an
unexpected tmux error remains visible instead of closing immediately. The host picker
is populated from live Tailscale status rather than a static inventory.

## Personal Doom keymap refresher

`SPC h d k` opens a compact inventory of the custom command groups from the public
configuration and active private layers. Doom's dashboard repeats the highest-value
prefixes—hosts (`SPC o h`), LLMs (`SPC o l`), DevDocs (`SPC h d D`), and the toggle
menu (`SPC t t`)—as a lightweight memory aid. Press any prefix and pause to see
its current commands through Which-Key.

## Mermaid diagrams in Emacs

Mermaid is rendered locally with `mmdc`; diagram source is never sent to a
remote service.

- In Org, use a file result such as `#+begin_src mermaid :file diagram.svg`.
  Type `<merm` then `TAB` at the beginning of a line to name and scaffold one.
  `C-c C-c` renders it and refreshes the inline image. `SPC m M` does the same
  but refuses to run unless point is in a Mermaid block.
- In Markdown, fenced `mermaid` blocks receive Mermaid syntax highlighting and
  live inline previews. `SPC m m` toggles the live overlays and `SPC m M`
  renders the visible window once. Preview PNGs live in Doom's cache, so opening
  a README does not create project files.
- In either Org or Markdown, `SPC m v` toggles a pristine reading view. It hides
  Mermaid source while keeping the rendered diagram visible; press it again to
  return to editing. In Org, non-Mermaid source blocks are left alone.
- Inline previews use up to 95% of the narrowest visible graphical window's
  text width, preserve aspect ratio, and stay centered when resized.
- In standalone `.mmd` or `.mermaid` files, Mermaid mode compiles to SVG.

Automatic Markdown previews are disabled over TRAMP. Org blocks remain
explicitly executed rather than running merely because a document was opened.
See `docs/decisions/016-mermaid-previews.md` for the design and safety rationale.
The hands-on Org workflow is available as
[`docs/howto/howto-mermaid.org`](docs/howto/howto-mermaid.org).

## Inline images in Org and Markdown

Inline previews use up to 95% of the document's text width. Standalone images
are centered by default. SVGs can scale up to the available width. Raster
previews, such as PNG and JPEG, are capped at 1,600 pixels and automatically
sized rasters stay at or below their native width. Markdown's Mermaid previews
use the same raster limit. All previews preserve aspect ratio.

In Org, use `#+ATTR_ORG: :width 600` above an image link to request a specific
width. The image shrinks in narrow windows to leave room for the margins.
Changing this line only changes the preview size; rerunning a Babel block
regenerates its image file and refreshes the preview. For a Babel result, put
the attribute immediately before `#+RESULTS:` so re-execution preserves it.
In Markdown, use `SPC m i` to toggle regular inline images.

Previews adapt about 200 ms after resizing a graphical Emacs window or
changing the layout. Previews are shared across windows showing the same
buffer, so sizing uses the narrowest visible graphical window across client
frames.

Left-click a local file or attachment preview to open the original in the
desktop's default viewer. Right-click to open it, copy its absolute path,
reveal it in the file manager, or refresh it after editing the image on disk.
On Linux, Reveal opens the containing folder. Excalidraw previews open the
editor, and YouTube thumbnails open the video.

## YouTube links in Org

Use `[[yt:VIDEO-ID][title]]` for a clickable title and put a bare
`[[yt:VIDEO-ID]]` link on the next line for an inline thumbnail. Both `RET` on
the link and a click on the thumbnail open the video in a browser. For a watch
list, put the titled link inside a `TODO` heading; it stays visible above the
thumbnail and can be marked `DONE` after watching. Thumbnails are downloaded
once into Doom's preview cache. HTML and Markdown export the title as a video
link and the thumbnail as a linked image, copying the cached image into the
adjacent `-assets` directory when available. This uses Org's native link
preview support and needs no additional package or `doom sync`.

## Excalidraw diagrams in Org

At the beginning of a line in Org, type `<excali` then `TAB` to name a new
Excalidraw drawing, insert its link, and open the editable `.excalidraw` file in
the PWA. Type `<merm` then `TAB` to name and insert a basic Mermaid flowchart
block. Saving in Excalidraw regenerates one opaque SVG for the inline Org
preview, including pasted images at their intended size. HTML export generates
a transparent SVG when needed, copies it into an adjacent `-assets` directory,
and fits it to the page width. Markdown export (`org-md-export-to-markdown`)
copies an opaque SVG into the same document-specific `-assets` directory and
inserts a relative image link, so an exported `readme.md` contains the drawing
preview without referring to the private `.excalidraw` source. While its Org
document is open, saving the drawing updates both its inline preview and any
existing HTML/Markdown asset copies. Re-export after reopening a closed
document to bring its assets up to date. Left-click the Org preview to reopen
it for editing. The `SPC m D`
(diagram) menu provides new, open-at-point, and rename actions. See
[`docs/howto/howto-excalidraw.org`](docs/howto/howto-excalidraw.org)
for a worksheet where you can bootstrap a diagram on the spot and follow the
complete edit/save/refresh loop. The same workflow runs on macOS and Windows;
on Windows, associate `.excalidraw` files with the installed Chrome Excalidraw
PWA once so `SPC m D o` can open the editor. Emacs's native file notifications
drive export on both platforms—no external watcher is required.

Save-triggered exports run in background processes, with independent jobs for
different drawings and one queued rerun for repeated saves of the same drawing.
Both opaque and needed transparent variants finish before previews and existing
document assets refresh. Failed exports retain diagnostics and the last good
SVG; unfinished or superseded output is not published. Explicit Org exports
wait for a fresh conversion before embedding an asset.
The shared pipeline lives in `config/doom/config-excalidraw-export.el`;
`emacs --batch -Q -l scripts/test-excalidraw-export.el` runs its offline tests.

The automatic SVG export fits all visible drawing elements. If a preview has a
large empty margin, look for an element left far from the diagram, move or
delete it in Excalidraw, and save. The exporter ignores elements already marked
deleted in Excalidraw's scene data, so old deleted content cannot enlarge the
preview. This filtering affects only the generated SVG, not the editable source.

## API, JSON, and data tools in Emacs

- `.http` files use REST Client; send the request at point with `SPC m e` and
  process responses with jq. REST Client blocks also work from Org Babel.
- `.jq` files use `jq-mode`. In a JSON buffer, `SPC m q` interactively filters
  the active region or the whole buffer; `RET` applies and `C-g` cancels. See
  [`docs/howto/howto-jq.org`](docs/howto/howto-jq.org).
- JSON files use tree-sitter editing. `SPC m v` renders the selected JSON (or
  the whole buffer) as a local PlantUML structure preview; `SPC m V` exports it
  as SVG or PNG.
- In an Org buffer, `SPC m a p` saves a clipboard image as an attachment,
  `SPC m a P` attaches an image path or URL from the kill ring, and images can
  be dragged directly into the buffer. The installers supply `pngpaste`,
  `wl-clipboard`, or ImageMagick as the platform clipboard backend.
- `M-x sqlite-mode-open-file` opens a database with editable table navigation
  and ad-hoc query commands from `sqlite-mode-extras`.
- Org-roam adds content search and link previews under `SPC m m`: `s` searches
  note contents, `b` previews backlinks, and `l` previews forward links.

## Public how-tos in org-roam

Org-roam keeps captures and daily notes in the active personal or work context,
but also indexes the provisioned guides under `docs/howto/`. This produces one
searchable graph without copying public operating knowledge into a private
repository. Private notes may link to these stable public nodes; backlinks stay
private because public guides never link back to private IDs.

## gptel in Emacs

The everyday paths are visual `SPC r` for an auto-applied rewrite and `SPC o l e`
for a quick explanation. Use Pi in a terminal for full-project agent work.
See [`docs/howto/howto-gptel.org`](docs/howto/howto-gptel.org) for a
short hands-on guide to rewrites, follow-up chats, context, and
choosing between a layer-selected primary provider and local LM Studio/MLX. The
public configuration is provider-neutral; a private `doom/post.el` registers the
subscription backend with `my/gptel-register-primary-backend`.
On the Apple Silicon local path, `sys llm start` loads the configured Qwen3.6
MLX model for gptel quick help and Pi, with one inference slot and a one-hour
idle unload timer. Pi advertises a 128K context for local requests; LM Studio
currently auto-sizes the MLX runtime context when loading it.

## Capture into Emacs org (macOS)

Capture the current page into `~/Documents/org/inbox.org` from the macOS Share Menu, using the one-time **Scrim + Captee for Emacs** App Store bundle (`scripts/install-scrim-captee-mac.sh` opens the page). A private layer may override the destination. Both apps are notarized, one-time purchases — no developer account, no unsigned-extension toggle.

Pipeline: Share Menu → **Captee** → `org-protocol://` → **Scrim** → `emacsclient` → capture template `L` → `inbox.org`.

One-time setup:

1. Buy + install the bundle, then **launch Scrim once** (it relays to the Emacs server via the auth file `~/.config/emacs/server/server`, which lives at Emacs's default location so Scrim finds it automatically; if not, Scrim menu → **Setup** → select that file).
2. **Pin the `org-protocol://` scheme to Scrim:** `duti -s com.yummymelon.scrim org-protocol` (or re-run `scripts/install-scrim-captee-mac.sh`). emacs-plus's **Emacs Client.app also claims `org-protocol://`** — without this pin, LaunchServices may route captures to it, which fails under the TCP server and spawns a stray Emacs.
3. **Captee → Settings** → Format **Org**, Payload **Capture**, Use **Protocol**, capture template key **L**.
4. Capture: in Safari, **Share button → Captee → Share to Emacs** (optionally select text first — it rides along in the body). Bind a global hotkey via **System Settings → Keyboard → Shortcuts** if you want one-key capture.

Requires the Doom `+org-protocol` flag, capture template `L`, and the Emacs server on **TCP** (`server-use-tcp t`) so the sandboxed Scrim can connect — all configured in `config/doom/config.el` / `config/shell/init.zsh`. Open Emacs frames via **Emacs Client.app / `emacsclient`**, not a second full `Emacs.app`. See `docs/decisions/010-safari-org-capture.md` for the rationale.

## Private configuration layers

The public configuration is complete on its own and uses portable defaults.
Private repositories can extend it without being named by this repository. Add
ordered directory symlinks beneath `~/.config/dotfiles/layers.d/`; each layer
may provide Doom, shell, Nushell, and Pi fragments. Early Doom settings load before Org,
while late commands load after the public config. Pi JSON is composed in layer order and
private agent context is appended to the public context.
See `docs/examples/profile/` for the layer contract.

For a complete rebuild, install this public repository first, then clone each
private repository and run its profile activation script. Private layers are
intentionally not cloned here: authentication, repository names, credentials,
and machine-specific tools remain private. After activation, restart Emacs and
open a new shell. Restore credentials separately through Keychain,
`auth-source`, or environment variables.

## Wallpaper

To match the `retro-gnu-meditate-levitate` Emacs icon (Nevrax Design Team), use [`assets/gnu/meditate-fs.jpg`](assets/gnu/meditate-fs.jpg) as desktop wallpaper. It is the unmodified [GNU original](https://www.gnu.org/graphics/meditate-fs.jpg).

## Further reading

- `AGENTS.md` — architecture, key packages, scripts, and tooling.
- `docs/decisions/` — Architecture Decision Records (ADRs) documenting design rationale.
