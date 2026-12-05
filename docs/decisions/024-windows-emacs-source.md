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

Windows activation uses dependency-free Rust console/GUI frontends sharing one
implementation: `emacs`, `runemacs`, `emacsclient`, `emacsclientw`, and the stable
`doom-launcher` GUI registration target. PowerShell functions, Nushell, external
editor settings, Start menu, Send to, Open with, folder actions and window relaunch
all use this policy. Frontend and icon paths stay fixed across accepted builds.
Current-user App Paths resolves all four conventional executable names to those
frontends, and persisted `EDITOR`/`VISUAL` points to the managed waiting client.
The installer atomically reconciles `doom-launcher.paths` alongside the binaries
with the accepted runtime, compiler, default server and bootstrap paths. Track
every frontend as a required Rust package output, not only the primary binary.
Warm activation probes and invokes the accepted native client without PowerShell.
Move the accepted compiler's `bin` to the end of runtime PATH, removing inherited
duplicates. This keeps system Python and active project environments ahead of
build tools while retaining access to runtime DLLs and the native compiler.
Use `SetDllDirectoryW` to give the compiler's DLLs precedence independently of
PATH; Windows propagates this search directory to child processes. PowerShell
restores its previous DLL directory after launching or on failure.
Do not copy runtime DLLs or add a separate runtime-library manifest. The explicit
build environment and deliberate raw diagnostic overrides remain compiler-first.
Only absent ordinary sessions invoke PowerShell 7.3+ with `CREATE_NO_WINDOW`, under
the existing singleton startup lock. The ensure-only bootstrap starts no frame;
the native frontend performs the requested open afterwards. Send bootstrap output
to a per-launch diagnostic file beside the server file, not pipes inherited by the
long-lived daemon; wait for PowerShell itself, not descendant handle closure.
Surface startup errors once with the log path and diagnostic content.
Evaluation, help/version client requests and explicit server selections must not
start a daemon. Preserve client wait/no-wait, frame and terminal semantics.
Only explicit no-init/batch/script or editor help/version requests select the
standalone runtime; unsupported editor startup flags fail instead of bypassing
managed routing. Reject alternate-editor overrides and remove inherited
`ALTERNATE_EDITOR`; raw executables remain accessible for deliberate diagnostics.
Desktop registration preserves file defaults and forwards literal file arguments;
native process arguments avoid nested alternate-editor quoting entirely.
Prepare changed shortcut contents and shell properties on an unpinned sibling,
then overwrite the original bytes in place. Do not call shell safe-save/Commit on
an existing managed link: the shell can follow its old file record to a `~RF*.TMP`
backup and persist that missing path as the pin. Preserve NTFS file identity and
test that invariant across target and metadata changes. Notify changed links
specifically; broadcast association changes only for actual association changes,
not window identity or ordinary link updates.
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
Taskbar pin membership and position belong to the user. Full installation must
not pin, unpin or reorder Doom or other apps; an unpinned Doom is a valid state.
All managed activation paths and graphical frames share the same app identity,
icon and relaunch metadata, so a user may pin Doom from any managed entry point
at any time. Never rewrite the binary Taskband registry or replace the user's pin
list. Only after all tooling and configuration steps succeed, the full install
uses the existing managed restart
implementation: notify/count down, save file-backed buffers, stop the verified
daemon, start the accepted build and verify a visible client frame. Initial setup
may start when the managed server file is absent; an existing unreachable server
still fails without launching a duplicate. Do not require a taskbar pin or shell
input to complete installation.
Use a read-only shell persistent-pin enumeration to snapshot membership and order
before and after shortcut reconciliation or explicit Explorer refresh. App
buttons and shortcut files are not proof of persistent membership. Scope menu discovery and
invocation to the intended button and associated popup; repeat focus/target checks
before input and invocation in explicit standalone maintenance tools, which are
not part of full installation. A healthy pin receives no input or state rewrite
even if its metadata changed. Never unpin/re-pin to refresh metadata.
Search display names do not establish canonical app identity; failed managed
activation, ambiguous buttons and unverifiable menus fail closed rather than
targeting a similarly named result.
The shell enumeration interface is undocumented and read-only; unsupported builds
must fail explicitly without registry fallback. Never infer or reconstruct missing
user pins. An unavailable desktop or changed unrelated persistent pin order is an
explicit failure, not a success-shaped fallback.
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
afterwards, including all unrelated persistent pins. Healthy repeated runs must not
restart the shell. Never restart Emacs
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
explicit standalone opt-outs remain available for diagnostics and batch use.
Compiler/PATH settings are process-local. Launching does
not compare current pins with the receipt: editing build inputs must not prevent
connecting to an existing daemon. Save/quit/start is the daemon workflow.

`sys restart [seconds]` provides notification, countdown, file-buffer saves and
managed-daemon restart on Windows (ADR-012). It reuses this accepted runtime and
the launch-lock-protected Doom launcher; it is not an always-running supervisor.

There is no stock selector, background restart manager, local Lisp backport stack, portable
distribution or release service. MSYS2/compiler upgrades may invalidate older
builds, so rebuilding is required; rolling dependencies are not bit-reproducible.
