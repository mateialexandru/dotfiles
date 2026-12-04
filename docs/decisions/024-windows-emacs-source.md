# 024 - One source-built Windows Emacs

Use an exact upstream Emacs revision with the reviewed Flymake/TRAMP fixes,
rather than maintaining local Lisp backports. The builder owns its pinned
source/bootstrap/options and isolated MSYS2 toolchain. Downloads are
hash-verified; normal pacman signatures remain enabled.
Full toolchain updates are explicit and refused while source Emacs is running.
Select the OS-native editor: x64 uses UCRT64 GCC with native compilation/AOT;
ARM64 uses native CLANGARM64 Clang and libraries, initially without native Lisp
compilation. Native ARM64 coverage is the priority; libgccjit is a separate
follow-up, not a prerequisite for the editor. Report and record that distinction.
The MSYS Unix runtime (including Bash) remains x64, as supported by MSYS2.

The x64 source stays unpatched. For ARM64, export a private copy of the pinned
source into each candidate, then apply hash-pinned MSYS2 ARM64/Clang and upstream
fortify compatibility inputs. Inputs already present
upstream must reverse-apply cleanly; incompatible inputs fail the build. Keep the
shared checkout pristine, retain the required security ancestors, and record all
portability-input identities in the cache and build report.

Keep generated sources, immutable builds, compiler, logs and reports under
ignored `.build\emacs\`. Reuse unchanged build inputs; atomically accept a new
candidate only after architecture, required-feature and TLS tests pass. Builds
with native Lisp compilation must additionally pass real native/AOT/async tests;
ARM64 builds explicitly skip only those compiler-specific checks.
Cache by source, options, toolchain inventory and explicit build-recipe version;
bump that version when compile/install semantics change. Orchestrator refactors
do not rebuild Emacs; changed tests revalidate the accepted binary. Original
build identity and immutable reports remain intact on revalidation. Failed
builds/checks preserve the previous acceptance.
Record completed candidates separately before validation, allowing a failed check
to be retried without recompilation after verifying the same inputs and executable
hash. Only passing validation promotes a candidate to acceptance.

The builder validates Emacs, not Doom. Existing setup owns Doom packages and
profiles; a separate post-setup smoke check covers Doom/Ghostel/Windows GUI.
Upstream Doctor diagnostics are not rewritten.

Managed Windows desktop entry points use the accepted matching native client
directly, reusing an existing frame. A PowerShell 7.3+ alternate editor starts the
managed daemon only when needed, with the same singleton startup lock. A small,
dependency-free Rust GUI executable creates that fallback with `CREATE_NO_WINDOW`;
PowerShell's `-WindowStyle Hidden` is too late to prevent the initial console.
The desktop registration helper builds/reuses it through the tracked Rust installer,
so `install.ps1` owns it without a separate repair step. It forwards literal file
arguments, captures failures and displays one startup-error dialog. Use
absolute Windows short paths in that alternate command to avoid Windows
emacsclient's nested-quote limitation; retain the managed PowerShell entry point
through the GUI wrapper when short paths are unavailable. Start menu, Send to,
Open with and folder actions share one registration helper, use the installed
icon, and preserve file defaults.
Keep one generic current-user Start menu entry, `Doom Emacs`. Retire stock Emacs
launch links only after registering the managed replacement. Redirect existing
stock Desktop, Send to and taskbar shortcuts; preserve document arguments and
unrelated applications. Parse Windows shortcut arguments with `CommandLineToArgvW`,
not substring matching. Explicit `-q`/`-Q`, `--no-init-file` and `--quick` shortcuts
remain opt-outs; a quoted filename containing `-q` is not an opt-out. The managed
GUI bridge and PowerShell `emacs`/`runemacs` preserve these options against the
accepted runtime without contacting or starting the Doom daemon. Explicit batch
and diagnostic modes remain available; do not uninstall stock distributions or
modify machine-wide shortcuts as part of this current-user reconciliation.
Connection probes unset `ALTERNATE_EDITOR` and omit alternate-editor arguments.
On Windows, `--alternate-editor=false` can hide a refused connection behind a
zero exit code; it is not a reliable way to disable fallback.
Shortcuts and Windows frames share the explicit `Dotfiles.DoomEmacs` AppUserModelID;
reconcile existing managed taskbar pins by AppUserModelID, regardless of filename,
as well as the canonical Doom pin, Start menu and Send to links. Preserve pinning
choices for unrelated apps; do not create duplicate Doom pins or alter unrelated
application pins.
The requested desired taskbar position is now explicit: keep Doom pinned first,
preserving all other apps' relative order. Reconcile through Windows UI Automation,
the shell's pin/unpin controls and normal drag-and-drop, never rewriting the binary
Taskband registry or replacing the user's pin list. Pin the registered app through
Windows Search if it has no taskbar button; do not launch a daemon during install.
Use stable taskbar command IDs and localized shell pin labels for Search. A receipt
ties the verified pin metadata to the current shell; unchanged first-position pins
must not receive input or rewrite state. Changed metadata re-pins only Doom to let
Windows rebuild its cached icon. An unavailable interactive desktop or changed
unrelated app order is an explicit failure, not a success-shaped fallback.
Set the frame's installed ICO through Emacs and its window identity through the
Windows property store, validating the HWND's owner and Emacs window class. This
per-frame integration does not start a daemon or change unrelated windows.
Reconcile the same shell icon, display name, and relaunch properties on existing
frames during installation; set them before the AppUserModelID. Use the compact
native GUI-wrapper relaunch command, not the longer expanded native-client
command, which exceeds the window property store's string limit. Notify Explorer
of changed links specifically, without restarting it or clearing unrelated caches.
An explicit `install.ps1 -RefreshTaskbar` may restart only the current user's
interactive Explorer shell to reconcile a stale pinned identity or icon. Match
buttons by AppUserModelID before labels; include Explorer-renamed `(2)` labels
when finding legacy identities. Correct metadata does not prove a rendered icon
is correct. Record a successful explicit refresh against the stable managed-link
metadata and new Explorer PID, so repeating it unchanged is a no-op. Fail rather
than report health when managed pins exist but their buttons cannot be inspected.
Check ownership, executable and session first; verify the new taskbar identity
afterwards. Healthy repeated runs must not restart the shell. Never restart Emacs
or manipulate unrelated pins for this migration.
Font reconciliation checks per-user registration and live Windows family
enumeration, not just downloaded files; activate repaired fonts and broadcast the
change. Install Symbols Nerd Font Mono explicitly for nerd-icons; patched coding
fonts do not substitute for its configured family. Doctor checks UI, coding, and
icon font families separately. Windows Terminal additionally requires Microsoft's
exact `Cascadia Code NF` family, not Nerd Fonts' `CaskaydiaCove NF`. Reconcile its
four static TTF faces from a checksum-pinned Microsoft archive for the current
user, preserving working external installations and Terminal settings.
Map Nerd Font private-use ranges explicitly with the `iso10646-1` registry:
otherwise Emacs treats a registry-less fontset entry as ASCII and excludes these
glyphs despite the font being installed. Check real BMP and supplementary glyphs,
not an ASCII-only font lookup. Scope a full-Unicode encoding override to the
Symbols family so the normal BMP-only `iso10646-1` encoding does not exclude
supplementary private-use icons. Do not change other families' encodings.
Refresh the existing Doom font cache after new fonts are installed, or if its
icon family cannot be resolved; unchanged installation must not reload fonts.
Plain PowerShell `emacs` file/folder calls follow the managed daemon path;
explicit editor flags remain available for diagnostics and batch use.
Compiler/PATH settings are process-local. Launching does
not compare current pins with the receipt: editing build inputs must not prevent
connecting to an existing daemon. Save/quit/start is the daemon workflow.

`sys restart [seconds]` provides notification, countdown, file-buffer saves and
managed-daemon restart on Windows (ADR-012). It reuses this accepted runtime and
the launch-lock-protected Doom launcher; it is not an always-running supervisor.

There is no stock selector, background restart manager, local Lisp backport stack, portable
distribution or release service. MSYS2/compiler upgrades may invalidate older
builds, so rebuilding is required; rolling dependencies are not bit-reproducible.
