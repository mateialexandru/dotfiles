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
managed daemon only when needed, with the same singleton startup lock. Use
absolute Windows short paths in that alternate command to avoid Windows
emacsclient's nested-quote limitation; retain the managed PowerShell entry point
when short paths are unavailable. Start menu, Send to, Open with and folder actions
share one registration helper, use the installed icon, and preserve file defaults.
Shortcuts and Windows frames share the explicit `Dotfiles.DoomEmacs` AppUserModelID;
reconcile an existing managed taskbar pin as well as Start menu and Send to links.
Set the frame's installed ICO through Emacs and its window identity through the
Windows property store, validating the HWND's owner and Emacs window class. This
per-frame integration does not start a daemon or change unrelated windows.
Reconcile the same shell icon, display name, and relaunch properties on existing
frames during installation; set them before the AppUserModelID. Use the compact
managed PowerShell relaunch command, not the longer expanded native-client
command, which exceeds the window property store's string limit. Notify Explorer
of changed links specifically, without restarting it or clearing unrelated caches.
An explicit `install.ps1 -RefreshTaskbar` may restart only the current user's
interactive Explorer shell if its visible managed pin retains an obsolete identity.
Check ownership, executable and session first; verify the new taskbar identity
afterwards. Healthy repeated runs must not restart the shell. Never restart Emacs
or manipulate unrelated pins for this migration.
Font reconciliation checks per-user registration and live Windows family
enumeration, not just downloaded files; activate repaired fonts and broadcast the
change. Install Symbols Nerd Font Mono explicitly for nerd-icons; patched coding
fonts do not substitute for its configured family. Doctor checks UI, coding, and
icon font families separately.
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
