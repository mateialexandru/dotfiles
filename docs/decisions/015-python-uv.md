# ADR-015: Python in Doom — uv owns environments, ruff owns style

**Status:** Accepted
**Date:** 2026-08-03

## Context

Python was half-provisioned. `install.sh` installed `uv` plus six global Python tools
(`pyright`, `black`, `isort`, `pyflakes`, `pytest`, `ruff`) as `uv tool`s, and
`sys check` checked for them — but Doom's `:lang python` module was enabled **with no
flags**. That combination gives a mode with syntax highlighting and nothing else: no LSP
hook, no virtualenv detection, no tree-sitter. The tools were on PATH and unreachable from
the editor.

Two further problems were latent in the tool list itself:

- **Global tools shadow project tools.** A `uv tool`-installed `pytest` lives in its own
  isolated environment and cannot see a project's dependencies. Running it against a real
  project fails on the first `import`.
- **`pyright` is a language server, but installed the same isolated way.** Left alone it
  type-checks against its own environment, so every third-party import in a project
  resolves to nothing.

Meanwhile Homebrew's `python@3.14` is marked externally managed (PEP 668), so the
system-wide `pip install` path that would otherwise paper over this is closed anyway —
which is the correct outcome, not an obstacle.

## Decision

Windows provisioning clarification: uv still owns project environments, but
global Pyright/Ruff may come from an existing approved package-manager install.
The Windows installer verifies and preserves those tools instead of forcing a
reinstall through uv. The full Windows installer enables missing-tool downloads
by default, with independent `-AllowPyrightDownloads:$false` and
`-AllowRuffDownloads:$false` opt-outs. Standalone helpers still require their
download flag. Missing Pyright uses the official npm package on every platform,
with the configured registry and existing Node runtime, rather than the
community-maintained Python wrapper. An exact `-PyrightVersion` (Windows) or
`--pyright-version` (Unix) override is optional; existing working installations,
including uv tools, are not migrated or upgraded. Windows retains
`-AllowUvDownloads` as an alias for `-AllowPyrightDownloads`. The Unix installer
offers `--no-pyright-downloads`; its existing `--no-uv-downloads` still requires
both Python editor tools beforehand for compatibility. Ruff remains a uv tool on
Unix, with an optional `--ruff-version`. New Windows Ruff installations
delegate to WinGet's `astral-sh.ruff` package (catalog pin 0.17.6), without a
local artifact downloader, hash manifest or PyPI fallback.
Ruff's WinGet permission remains separate from Pyright's npm permission.
Working Ruff installations from other approved managers are still preserved.
Organizational approval of the distribution must be established separately;
download flags do not permit bypassing a network/security block. uv retains
ownership of project environments and Python dependency resolution.

Security revision (2026-11-13): browser Markdown preview and its stock HTML
compiler pipeline are disabled rather than replaced with a custom renderer.
Dotfiles does not patch Emacs internals or intercept Ghostel native loading.
Upstream security updates remain necessary.

macOS amendment (2026-12-03): use the already-provisioned Pandoc as Markdown's
compiler with raw HTML disabled, and send preview commands to EWW rather than
an external browser. EWW does not run page JavaScript. Keep the stock fallback
compiler list empty and `+grip` disabled. Windows and Linux retain the earlier
disabled-preview policy.

[Doom modules PR #110](https://github.com/doomemacs/modules/pull/110) tracks
the upstream doctor fix for an intentionally empty compiler list. After it is
merged and included in this repo's Doom version, recheck the Windows/Linux
doctor output and update the README note.

Both uv and uvx must be at least 0.13.4; a working
but vulnerable version is not considered satisfied. A stale standard local
copy can be retired with rollback only if a patched WinGet copy already exists.
Custom installations require explicit owner-managed repair. These choices do
not bypass or remediate the previous Python-host network block.

Windows runtime ownership (2026-11-18): `install-python-runtime.ps1` reuses a
stable, non-venv, non-free-threaded 64-bit CPython 3.12+ after checking the native
runtime and its Python Software Foundation Authenticode signature. Missing
runtimes are installed by the official Python Install Manager (documented Store
product `9NQ7512CXL7T`) from the signed python.org Windows feed, default series
3.13. The repository supplies the feed's required publisher/signature settings.
No custom runtime downloader, MSI installer or fallback distribution is added.
Existing suitable runtimes are not upgraded. uv/uvx come from Astral's documented
WinGet package and retain the existing minimum-version check. New uv installations
explicitly use current-user scope and the native architecture, avoiding an
administrator-owned portable installation. Existing working WinGet installations
in either scope are preserved. An inaccessible machine installation is not
silently shadowed or repaired by changing permissions; migrate it explicitly
through WinGet with administrator consent. No alternate distribution is tried.
Windows setup persists `UV_PYTHON_DOWNLOADS=never` and
`UV_PYTHON_PREFERENCE=only-system`; uv
still manages project virtual environments and dependencies, not Windows base
runtimes. These settings prohibit uv-managed runtimes, not every third-party
system Python; infrastructure consumers use the shared signature-checking resolver.
Work layers consume that resolver rather than maintaining a second policy.
`sys check` checks both runtime and uv policy. Non-Windows runtime ownership is unchanged.
Windows setup also publishes the verified runtime on the current user's PATH.
Interpreter discovery runs with a bounded wait and an inherited
`SEM_FAILCRITICALERRORS` error mode, restored immediately in the parent after
process creation. Broken candidates therefore return loader failures rather than
blocking onboarding on a modal missing-DLL dialog. This does not set `UV_PYTHON`:
uv still performs its normal discovery and honors project version requests.
Machine-wide stale PATH entries are not silently rewritten by the bootstrap.

Emacs runtime launchers move the accepted MSYS2 compiler's `bin` to the end of
PATH, removing inherited duplicates. Its DLLs and native compiler remain
available without copying runtime libraries or changing the activation manifest.
Set Windows' inherited DLL search directory to the compiler's `bin` so unrelated
PATH entries cannot supply incompatible Emacs DLLs; restore it in the parent shell.
Build-tool Python must not shadow system CPython or an explicitly activated
project environment in Emacs or its child terminals. Explicit builds and raw
diagnostics may use compiler-first environments. Do not auto-activate a shared
device venv: projects use their own `.venv`; standalone scripts use PEP 723 metadata
or `uv run --isolated --with` dependencies. Script startup must not install
packages into its base interpreter.

**uv owns Python dependency resolution and, outside Windows, runtime downloads. Global Python
editor tools are Pyright and Ruff; Ruff is the single style/lint binary. On
macOS/Linux, Pipenv and the maintained nose-py3 fork provide optional commands
already exposed by Doom's Python module. They do not replace project-local test
dependencies.**

### Environments: the `+uv` module flag

Doom's `:lang python` carries a `+uv` flag (`uv-mode`), which registers
`+python-uv-mode-set-auto-h` on `python-mode-local-vars-hook` and `doom-switch-buffer-hook`.
Opening any file under a uv project activates that project's `.venv` with no prompt and
surfaces `UV:<version>` in the modeline. `uv.lock` is mapped to `conf-toml-mode`.

This replaces the `+pyenv` / `+poetry` / `+conda` alternatives. `+uv` and `+pyenv` are
mutually exclusive per the module's own documentation, and uv already subsumes what pyenv
does (it installs and pins interpreters).

Module line:

```elisp
(python +lsp +pyright +uv +tree-sitter)
```

### Style and lint: ruff only

`ruff format` is black-compatible and `ruff check --select I --fix` does what isort does, in
one binary, roughly two orders of magnitude faster. `config/doom/config-python.el` points apheleia
at `(ruff-isort ruff)` for both `python-mode` and `python-ts-mode` — both are needed because
`+tree-sitter` means `python-ts-mode` is what actually runs. `python-check-command` and the
flycheck checker follow suit; `python-flake8` and `python-pylint` are disabled so flycheck
does not shell out to tools that are no longer installed.

`black`, `isort`, and `pyflakes` are therefore uninstalled by `install.sh`, not merely
dropped from the install list — a stale shim in `~/.local/bin` would keep winning on PATH.

### Type checking: pyright, pointed at the project venv

`lsp-pyright-venv-directory` is set to `.venv`, so pyright resolves imports against the
environment `uv sync` created rather than its own. This single setting is what makes the
LSP experience correct; without it the server runs but reports phantom import errors.

The `lsp` module is bare (lsp-mode, Doom's default), so `+pyright` applies — the module
gates `lsp-pyright` on `:tools lsp -eglot`.

Astral's `ty` is the direction of travel and is what Doom's module README now recommends.
It is still preview-grade, so pyright stays for now; the swap is one line in `install.sh`
plus an lsp-mode priority setting.

### Tests: `uv run pytest`

`python-pytest-executable` is set to `"uv run pytest"`. uv resolves the project venv itself,
so `SPC m t a` works from any buffer without the venv being active in the Emacs process, and
pytest comes from the project's own lockfile at the project's own pinned version.

The Unix installer also provides `pipenv` and `nosetests` through isolated uv
tools because Doom's default Python module exposes both commands. `nose-py3`
provides the latter; original nose is unmaintained. These global commands are
for Pipenv and legacy nose projects. They do not see a uv project's dependencies,
so uv projects continue to use `uv run pytest`. The installer's
`--no-uv-downloads` switch skips missing optional commands.

### Editor integration: lean on what already exists

Three things people commonly hand-roll for uv are already handled, and are deliberately
*not* reimplemented here:

- **Venv activation.** The widely-circulated `uv-activate` function (mclare.blog) is exactly
  what `uv-mode-set` already does — `exec-path`, `PATH`, `VIRTUAL_ENV`, `pythonic-activate`
  — and `+uv` calls it automatically on every buffer switch, so there is nothing to invoke.
  The post predates the module flag.
- **Ruff quickfixes.** `lsp-ruff` ships in lsp-mode's default `lsp-client-packages` and is
  registered `:add-on? t`, so `ruff server` attaches *alongside* pyright with no
  configuration. Verified live: a buffer reports both `pyright:NNN` and `ruff:NNN`, and
  `SPC c a` offers "Remove unused import", "Fix all auto-fixable problems" and "Organize
  imports" from ruff plus pyright's own actions.
- **Imports.** pyright's `python.analysis.autoImportCompletions` defaults on, so completing
  an unimported symbol inserts its import; `SPC c a` / `SPC c o` cover the rest.

Two gaps are real, and both are small:

- **projectile had no uv type.** A uv project matched `python-toml`, so `SPC p t` ran
  `python -m unittest discover` and `SPC p c` ran `python -m build`. Registering
  `python-uv` on `uv.lock` (registration prepends, so it wins) maps these onto
  `uv run pytest`, `uv build`, `uv sync`, `uv run`.
- **`compile-command`** defaults to `uv run <file>` in python buffers, so `SPC c c` runs the
  file through the right interpreter whether it is a project member or a PEP 723 script.

### Bootstrapping: the only bespoke commands

uv cannot infer which distribution an `import` refers to, so that one step is scripted.
New-project creation is available at `SPC p n`; the infrequent adoption commands
remain available through `M-x`. `uv add`, `uv sync` and friends stay shell
commands rather than becoming editor wrappers:

| Key | Command | Effect |
|-----|---------|--------|
| `SPC p n` | `+python/uv-new-project` | Choose a simple app (`main.py`), installable CLI package, or library; create beside the current project by default, then switch to its workspace and open the entry file |
| `M-x +python/uv-adopt-file` | `+python/uv-adopt-file` | moves this file into a new isolated project with its dependencies |
| `M-x +python/uv-adopt-script` | `+python/uv-adopt-script` | gives this file a PEP 723 header instead — no project, `uv run` anywhere |

Python buffers use `SPC e` to evaluate the current line, or the selected region
when one is active. `SPC E` evaluates the enclosing function or class,
including decorators. Visual `SPC e`, `SPC m e`, and insert-mode `C-c e` use
the same line-or-region behavior. The commands do not enter
the `.` repeat history, leaving `.` for edits. When no Python process exists,
the first eval starts Doom's REPL and immediately sends the requested code.
`SPC m b` evaluates the buffer. Evaluation captures
output from the same live
Python process, showing short results inline and longer ones in a popup. This
supports exploration without taking the `SPC m t` pytest bindings. Synchronous
capture can block Emacs while code runs, so long-running work uses Doom's
existing `SPC c s` send-to-REPL command.

Import→distribution mapping is pipreqs run through `uvx` (nothing to install; it maps `PIL`
to `Pillow`, `bs4` to `beautifulsoup4`, and skips stdlib and sibling modules). Two details
matter:

- **The file is copied somewhere empty before scanning.** Adopting one script out of a
  directory of them must not pick up its neighbours' imports.
- **Modules found beside the file are subtracted from the result.** The isolation above
  also hides the file's own siblings from pipreqs, which then looks them up on PyPI. If a
  package of that name happens to exist, it lands in the install list — a local
  `helpers.py` silently becoming a dependency on some stranger's `helpers`. That is
  dependency confusion, so local module names are removed from both the seed and the
  warning.
- **Unresolvable imports are surfaced, not dropped.** pipreqs silently discards imports it
  cannot map — `cv2` has no PyPI package of that name and wants `opencv-python`. Those are
  named in the prompt, and the seeded list is editable before anything installs.
- **The prompt keeps `uv add:` adjacent to the editable text.** With the warning rendered
  as a bare prefix the seed reads as part of it; the first real-world use was reported as
  "unresolved edtrace regex tiktoken" when those three were in fact the correct seed and
  the unresolved pair was `lecture_util`/`references`.

Directory-wide scanning was tried and abandoned: pipreqs descends into `.venv` and reports
the optional imports buried inside installed libraries (`brotli`, `pyodide`, `cchardet`) as
project dependencies. Scanning is single-file only.

## Consequences

- Global Python language tools drop from six to two (`pyright`, `ruff`). `sys check`
  checks the same two; enabled editor utilities are checked separately.
- Anything project-specific (pytest, mypy, nox, ...) is a project dependency invoked through
  `uv run`, which is where version pinning belongs.
- New project setup uses `uv init` and `uv add --dev pytest ruff`; opening a file is
  then enough to get LSP, format-on-save, lint, and a project-local test runner.
  Runtime dependencies are added with `uv add <package>`. Nothing to activate.
- The Emacs new-project command uses `uv init --app --no-package` for a simple
  app, opening its generated `main.py`. Packaged CLI apps and libraries remain
  separate choices with `src/` layouts. It adds pytest and Ruff to the dev group,
  registers the project, and enters its workspace.
- A project without a `.venv` gets no venv activation and pyright falls back to the
  interpreter on PATH. This is the correct failure mode — `uv sync` fixes it.
- `+lsp`, `+pyright`, `+uv`, and `+tree-sitter` are module flags, so they need
  `doom sync` and a restart, unlike `config-python.el` itself.

## Alternatives considered

- **[uv.el](https://github.com/Ethan0456/uv.el)** — a transient over every uv subcommand.
  Rejected on maintenance grounds this repo weighs heavily: 23 commits all landed on
  2026-04-28, nothing since, no license file, not on MELPA. It also wouldn't cover the one
  thing that needed writing (adopting a file with its dependencies) — it wraps subcommands,
  which is the part deliberately left to the shell.
- **[pet](https://github.com/wyuenho/emacs-pet)** — detects venvs across poetry/pipenv/uv/
  pdm/hatch/pixi and configures every tool from them. Well-built, but it solves the problem
  `+uv` already solves for the one tool in use here, and wants `dasel`/`yq` for TOML.
- **A `SPC m u` wrapper per uv subcommand** (add/remove/sync/lock/upgrade). Built, then
  removed: they are one-line shell commands with no editor state to contribute, and the repo
  has Ghostel and Eshell a keystroke away.

- **`+poetry` / `+pipenv` / `+conda`** — all solve environment management, none is what the
  rig already installs. uv is already in `install.sh` and is strictly faster.
- **Keep black + isort.** Two more binaries to install and health-check for output ruff
  already produces. Retained only as a fallback if a project's CI pins black specifically —
  in which case it belongs in that project's dev dependencies, not globally.
- **`ty` now.** Recommended by Doom, matches the Astral stack, but preview-grade; pyright is
  already installed, health-checked, and mature.
- **Global `pytest`.** Cannot see project dependencies. `uv run pytest` is the same
  keystroke with correct resolution.

## References

- [uv](https://github.com/astral-sh/uv) · [ruff](https://github.com/astral-sh/ruff) · [ty](https://github.com/astral-sh/ty)
- `~/.config/emacs/sources/doom+/modules/lang/python/README.org` — module flags
- [PEP 668](https://peps.python.org/pep-0668/) — externally managed environments
- ADR-012 (`sys` ops wrapper), ADR-001 (LSP client choice)
