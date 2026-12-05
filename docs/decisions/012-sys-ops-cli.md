# ADR-012: `sys` — cross-platform operations CLI + confidence pass

**Status:** Accepted
**Date:** 2026-07-26
**Revised:** 2026-09-15

## Context

Daily Emacs/dotfiles operations (sync after `packages.el`, restart the daemon,
run `doom doctor`, reinstall) were a grab-bag of long commands and script paths
(`~/.config/emacs/bin/doom sync`, `brew services restart …`, `bash install.sh`).
A justfile originally collected them, reachable only from the repo directory and through
a zsh function. That made the advertised interface Unix-specific: shared-looking recipes
used Bash, `$HOME`, and Unix Doom paths, while Windows had neither a wrapper nor matching
operations.

Two gaps remained:

- **No global entry.** The recipes were useful but you had to be in `~/Source/dotfiles`
  to run them.
- **No single "is everything in good shape?" answer.** `doom doctor` covers Emacs
  internals but says nothing about the *system* the daemon depends on: the config
  symlink, the daemon itself, LSP servers and formatters on PATH, the Roslyn DLL,
  the Scrim capture pin, the excalidraw toolchain, the tailnet ssh block. These fail
  independently and silently — a missing `pyright` just means Python IDE quietly dies.

## Decision

A single compiled command, **`sys`**, provides the same entry point on macOS, Linux, and
Windows. It is a small dependency-free Rust program under `tools/sys/`. The public
bootstrap remains `install.sh` / `install.ps1`; each installer builds `sys`, after which
`sys install` is the uniform repair path.

The CLI owns command discovery and exit-code propagation. Shared operations locate the
platform's Doom launcher; install, update, and check dispatch to platform scripts.
Deliberately platform-specific features report a clear unsupported error rather
than pretending that launchd or Homebrew services exist on Windows.

Windows reconciliation uses `install.ps1` as the single public entry point.
Unchanged runs do not reinstall Rust binaries, rewrite repository-managed
generated configuration, recreate correct links, or rewrite shell registrations.
Doom sync is change-tracked against local configuration, the selected core/build,
and generated outputs. Unchanged installs neither check upstream Doom releases nor
regenerate profiles. Upgrades are explicit through `sys doom upgrade` (also part of
the broader `sys update` operation). The Windows wrapper preserves explicit package
pins and detached core revisions, refuses uncommitted Doom source changes, and
checks packages even when the core is already current. No blanket unpin or forced
rebuild is requested. Networked upgrade failures propagate.
Unattended Windows upgrades suppress Doom's confirmation prompts. The Windows
launcher loads `scripts/doom-upgrade.el` before package initialization, permitting
only safe Straight branch checkout/creation and fast-forward
actions in suppressed prompts, including detached package checkouts. Destructive
or unknown actions require review; repeating an unchanged prompt fails explicitly
rather than entering an unbounded normalization loop. Interactive prompts remain.
Expensive Rust and Doom source-derived operations keep content fingerprints under
`%LOCALAPPDATA%\dotfiles\install-state`; both inputs and generated outputs are
checked, so missing or edited outputs invalidate a previous successful result.
Failed operations never receive a completion receipt. These receipts are not
package approval or a substitute for health checks. Private layer hooks must
follow the same idempotency contract.

After all Windows full-install steps succeed, installation deliberately refreshes
the editor session even when generated configuration is unchanged: reuse the
managed restart/save path and verify its client window. Taskbar pinning and order
remain user-owned; installation does not create or move pins. Initial setup may
start an absent daemon when no managed server file exists. Health checks do not restart the editor, and
installation failures do not proceed to this final lifecycle step.

Windows managed scripts require PowerShell 7.3+ (`pwsh`), including bootstrap.
See ADR-024 for the single source-built Emacs and matching client workflow.

Windows Doom operations use the repository's `scripts/invoke-doom.ps1` to check
the real Emacs exit code. The wrapper selects the accepted build and matching
compiler, adding that runtime to the child process PATH before Emacs can cache a failed DLL
load, and limits native compilation to two workers. It neither changes the
global PATH nor provisions compiler packages. The same wrapper is used by setup.

The top-level vocabulary describes whole-system intent:

- `install` converges the machine on the checkout: install missing dependencies and
  repair configuration without checking upstream Doom upgrades;
- `update` upgrades package-manager packages, globally managed tools, Doom packages,
  and the compiled `hack` helper, then checks the result;
- `check` validates the complete environment without changing it.

Read-only provider extension (2026-11-18): `status [provider]` runs registered
local status scripts; `check [provider]` either selects one provider or combines
the platform baseline with all registered checks. Registration is a directory
(typically a junction/symlink owned by an overlay installer) in
`~/.config/sys/providers.d/<name>`, with platform-specific `status.ps1`/`check.ps1`
or `status.sh`/`check.sh` entry points. Public sys knows no private checkout,
endpoint or credentials. Provider scripts own their domain logic and print plain
health/advisory/failure lines. Paused/optional/unprepared states are advisory,
not claims of readiness. A provider failure never suppresses later checks.
The CLI validates provider names, disables interactive input and enforces a
15-second per-provider deadline. `SYS_CONFIG_DIR` supports other registry
locations; `SYS_PROVIDER_TIMEOUT_SECONDS` permits 1-300 seconds. Only trusted
scripts should be registered; providers must bound I/O and not launch background
processes. This preserves the dependency-free CLI and platform script boundary.

Doom-only operations are namespaced as `doom sync`, `doom doctor`, and `doom upgrade`; `restart`,
`vanilla`, and `llm` remain focused operational commands. `update` deliberately does not
pull the dotfiles repository: selecting and integrating source changes remains an
explicit Git operation.

The checkout is found from `SYS_DOTFILES_DIR`, the current directory, the path
baked in when the local binary was built, or the conventional `~/Source/dotfiles` path.
This avoids a shell alias and still permits a nonstandard checkout.

When `sys install` dispatches to an installer it sets `SYS_SKIP_SELF_INSTALL=1`. This
avoids trying to replace the currently executing binary, which Windows forbids. A direct
`install.sh` / `install.ps1` bootstrap still builds or updates `sys` normally.

The name moved from `atelier` to `keeper`, then to the deliberately plain `sys`: short,
easy to type, and accurate for a tool operating the configured system. `hack` remains a
separate tool because repository/worktree management is a distinct concern.

On macOS, `restart` invokes `scripts/restart-emacs-mac.sh` and converges on one daemon
with a client frame:

1. **Warn and save.** Notify, wait the requested countdown (10 seconds by
   default), and save the daemon's modified file buffers. Standalone windows
   close after the countdown, so save their edits before it ends.
2. **Stop every old process.** Stop the launchd service to suspend KeepAlive,
   terminate every Emacs process, and force-close any that do not exit. The
   script will not start the service until none remain.
3. **Start and verify.** Start the service once, wait for the new daemon to
   answer through the default TCP server file, then call `emacsclient -c -n`
   against that exact file. Verify no second Emacs process appeared.

Installation replaces the bundled Emacs Client.app AppleScript, which calls
`open -a Emacs` even after `emacsclient` succeeds. The patched app connects
only to the verified TCP server and never falls back to a second Emacs.
Calls that might hang use a perl-`alarm` timeout because stock macOS lacks
coreutils `timeout`.

On Windows, `restart [seconds]` invokes `scripts/restart-emacs-windows.ps1`.
It posts a BurntToast notification and waits 10 seconds by default (0-3600
accepted; Ctrl+C cancels during the wait). The explicit managed server file
identifies an Emacs PID in the current Windows session. A separate per-user
restart mutex rejects overlapping restarts. After the countdown, file-backed
buffers are saved in a bounded client call; a save failure aborts without
queueing a shutdown. Each mutating client expression rechecks the daemon PID.
Shutdown suppresses confirmation prompts and allows 10 seconds before force-stopping
only that verified PID. A stop failure never starts a replacement.
The existing launch-lock-protected Doom launcher selects the accepted source
build, waits for readiness, and connects its matching GUI client. Restart
verifies a new daemon PID and a visible graphical frame. Unrelated Emacs
processes are never stopped. An unreachable daemon cannot be safely identified
and fails without launching a duplicate. Non-file buffers and running jobs
are not preserved. Linux restart remains unsupported.

### `sys check` (`scripts/sys-health.sh`)

Full pass, one plain KISS line per check, hard `exit 1` if any check fails, summary
tail. Colour only on a tty. Checks: doom symlink · daemon · native-comp queue ·
doom doctor · core tools · Ghostel native module · Roslyn DLL · eglot LSP servers · apheleia formatters ·
Emacs Client.app · org-protocol→Scrim pin · excalidraw toolchain · ssh ControlMaster.

Three design rules keep it honest rather than noisy:

1. **Gate on the symptom, not the remedy.** A check fails only on a *live* break, not
   on a missing *mitigation*. The libgccjit `LIBRARY_PATH` bake (ADR-009) is a remedy
   for a boot-abort; if the daemon is reachable, native-comp demonstrably works, so an
   unbaked env is advisory `[..]`, not `[X]`. Same for `doom doctor` warnings (benign
   in bulk) and a draining native-comp queue (transient).

2. **Reachability is the source of truth for the daemon.** `emacsclient --eval t` is
   authoritative — not the `brew services` label, which shows a stale `error`/`stopped`
   after a launchd last-exit while the daemon still serves. Ping first; the service
   label is informational (and a `sys restart` clears it). See ADR-009 amendment.

3. **Every failure names its fix.** Almost always `sys install` (the idempotent
   installer *is* the repair path); Scrim/excalidraw point at their standalone scripts.

Three output states: `[ok]` pass · `[X]` fail (red, counts, exits 1) · `[..]` advisory
(latent/transient, never fails). Mac-only checks (daemon service label, libgccjit env,
Client.app, org-protocol pin) are guarded behind `uname == Darwin`.

## Consequences

- `sys check` from any shell → green/red verdict on the whole rig in one screen;
  suitable as a pre-flight gate (hard exit) or a quick confidence glance.
- Building it surfaced a real latent break: uv tools (`pyright black ruff isort pytest`)
  install to `~/.local/bin`, which was **not on PATH** — so Python LSP and format-on-save
  were silently dead in Doom (exec-path-from-shell inherits the same PATH). Fixed at the
  root by adding `~/.local/bin` to PATH in `config/shell/init.zsh`, alongside the existing
  `~/.dotnet/tools`. The health check now guards against regressions.
- The check set tracks the install surface: adding an installer-managed tool/LSP/formatter
  means adding one line here, or `sys check` gives false confidence.
- `sys doom doctor` remains the deep dive; `sys check` is the breadth pass and only
  reports doom doctor's *warning count*, not its full output.

## Alternatives considered

- **Extend `doom doctor`** — it's Emacs-internal and not ours to fork; it can't see the
  daemon service, PATH tools, App Store pins, or the ssh block. `sys check` wraps it
  as one of thirteen checks rather than replacing it.
- **Per-check exit granularity / machine-readable output** — deferred. Plain lines +
  single aggregate exit code cover the "am I good?" use; JSON can come if something
  consumes it.
- **Gate the daemon on `brew services` state** — rejected; the label lies (stale
  last-exit) while the daemon serves. Ping is truth.
- **Keep `atelier`** — fine name, but undocumented and colliding conceptually with
  `workshop`.
- **Keep Just and add PowerShell recipes** — still duplicates path discovery and platform
  behavior across Just, Bash, and PowerShell, and still needs a global Windows entry.
- **One cross-platform PowerShell script** — adds PowerShell as a Unix runtime dependency;
  Rust is already installed for `hack` and produces one native executable.

## References

- ADR-009 — macOS emacs-plus@30 daemon/client + the libgccjit `LIBRARY_PATH` fix and
  native-comp queue this health pass probes; amended with the brew-services-vs-ping truth.
- ADR-010 — Safari → org capture via the Scrim `org-protocol` pin that check 11 verifies.
- ADR-008 — excalidraw toolchain (`fswatch` + `excalidraw-cli`) that check 12 verifies.
- ADR-006 — `hack`/`workshop` worktree tooling, kept separate from system operations.
