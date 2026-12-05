# ADR-001: Emacs Package Choices for Long-term Support

**Status:** Accepted
**Date:** 2026-01-31

## Context

Choosing Emacs packages for language support, code navigation, and shell enhancement. Priority: long-term maintenance, stability, and integration with Emacs core.

## Decisions

### Maintained package patches

Apply the gnuplot `incf` to `cl-incf` compatibility fix to a copied build file
in a custom Straight build step before compilation, replacing any build symlink
before writing. Do not patch the upstream checkout: Doom may rebuild packages
before updating them, so even stashing a source patch before an upgrade can
recreate the dirty-worktree blocker.

### 1. LSP Client: lsp-mode (Doom's default)

**Choice:** bare `:tools lsp` — no `+eglot` flag, so lsp-mode + lsp-ui

**Rationale:**
- It is what Doom ships by default, so it is the best-tested path through every `+lsp`
  language module and needs no per-language re-wiring
- Language modules gate features on it: `:lang python +pyright` pulls `lsp-pyright` only
  under `:tools lsp -eglot`
- Richer out of the box (lsp-ui, `lsp-install-server`, workspace configuration per client)

On macOS, preload lsp-mode's client packages during Emacs startup. Its deferred
first-file timer otherwise performs that synchronous load during the first
redisplay after opening a Python buffer, causing a multi-second first scroll.
Start Python LSP during file opening rather than from Doom's zero-delay idle
timer, so its remaining setup does not interrupt the first scroll. The
smooth-scroll module remains enabled.

eglot was the original choice here — built into Emacs core since v29, minimal, no external
dependencies. Trading that for the default path was judged worth it: staying on Doom's
default is itself a long-term-support argument, since it is the configuration upstream
exercises. See the revision note at the end of this ADR.

#### PowerShell workflow (2026-11-18)

Use Doom's `sh +powershell` integration with classic `powershell-mode`.
Keep PSES on demand through the existing lsp-mode client, reusing an installed
server rather than downloading tools on file visits. Scope workspaces to the
nearest Scripts tree where available. Pester navigation extends Imenu, while
tests use standard compilation buffers and the installed Pester version.
Disable recursive file watching for PSES only, including asynchronous server
registrations, so it cannot enumerate the surrounding C++ checkout.
Include selected installed module sources (Pester by default) as explicit PSES
library roots at initialization. Reuse its parser and cache instead of starting
command-discovery shells or implementing another indexer. Keep PowerShell
definition lookup on LSP rather than inheriting broad Doom text-search fallbacks.
Formatting is manual. This avoids a separate native grammar, duplicate terminal
integration, and unintended migration of legacy Pester assertion syntax.

### 2. C# Language Server: Microsoft Roslyn LSP

**Choice:** `Microsoft.CodeAnalysis.LanguageServer` (same server VS Code uses)

**Rationale:**
- **The reference implementation:** This is the exact C# language server that powers VS Code's C# extension
- Active development by Microsoft, best feature coverage
- OmniSharp-Roslyn is deprecated in VS Code (2025)
- SofusA/csharp-language-server is deprecated
- csharp-ls (razzmatazz) is community-maintained, active, but third-party

**Installation:** `scripts\install-roslyn-lsp.ps1` (downloads NuGet package, extracts to `%LOCALAPPDATA%\roslyn-lsp\`)
The Windows bootstrap selects the native .NET 10 LTS SDK; existing SDKs and
runtimes remain installed for older projects.
Use the OS-native `win-arm64` or `win-x64` package. Preserve an existing matching
server; replacing a mismatched installation requires explicit `-Reinstall`,
with the old server retained until the native download and layout checks pass.

**Launch:** `dotnet Microsoft.CodeAnalysis.LanguageServer.dll --stdio` (eglot launches directly, stdio transport)

**Transport:** Roslyn v5.0.0+ supports `--stdio` (added in [PR #76437](https://github.com/dotnet/roslyn/pull/76437), January 2025). This makes Roslyn use standard stdin/stdout for LSP communication — the same transport eglot uses with clangd, pyright, and every other LSP server. Neovim's `roslyn.nvim` also uses `--stdio`.

**Note:** Requires a `.sln` or `.csproj` in the project - won't work on loose `.cs` files.

#### Capabilities & Keybindings

Roslyn reports a rich set of LSP capabilities. The table below documents what's available and how to access each feature:

| Key | Feature | Function | Notes |
|-----|---------|----------|-------|
| `gd` | Go to definition | `+lookup/definition` | Requires URI colon fix (see below) |
| `gD` | Find references | `+lookup/references` | |
| `gI` | Find implementations | `eglot-find-implementation` | |
| `K` | Hover / docs | `+lookup/documentation` | Type info, XML docs |
| `SPC c a` | Code actions | `eglot-code-actions` | Refactors, quick fixes |
| `SPC c r` | Rename symbol | `eglot-rename` | Project-wide rename |
| `SPC c j` | Workspace symbols | `consult-eglot-symbols` | Fuzzy search all symbols |
| `SPC c f` | Format buffer | `+format/region-or-buffer` | |
| `SPC c T` | Find type definition | `eglot-find-typeDefinition` | Jump to type of a variable |
| `SPC c h` | Toggle inlay hints | `eglot-inlay-hints-mode` | Type hints on `var`, parameter names |
| `SPC c o` | Organize imports | `eglot-code-action-organize-imports` | Sort/remove usings |
| `SPC c q` | Quick fix | `eglot-code-action-quickfix` | Apply first available fix |
| Auto | Completion | corfu | Powered by Roslyn |
| Auto | Signature help | eldoc | Parameter info on function calls |
| Auto | Document highlight | automatic | Highlights symbol under cursor |
| Auto | Semantic tokens | automatic | Enhanced syntax highlighting |

**Windows URI fix:** eglot encodes `:` as `%3A` in file URIs (`file:///c%3A/...`), which causes Roslyn's `CreateAbsoluteUri` to throw `UriFormatException`. Fixed by `(aset eglot--uri-path-allowed-chars ?: t)` in config.el — allows colons in URI paths so drive letters are encoded correctly as `file:///c:/...`.

**Project discovery fix (2026-02):** Two issues prevented Roslyn from loading the real `.sln`/`.csproj`:

1. **File-based programs:** Roslyn v5 on .NET 10 SDK enables "file-based programs" by default. When eglot returns `null` for `projects.dotnet_enable_file_based_programs` in `workspace/configuration`, Roslyn defaults to `true` and creates synthetic `.csproj` files under `dotnet/runfile/` temp paths instead of loading the real project. Fixed with `eglot-workspace-configuration` (`setq-default` required — the variable is `defvar-local`, so plain `setq` only sets it in the buffer current at load time, not in eglot's temp buffer that handles `workspace/configuration` requests).

2. **Solution discovery:** The standalone Roslyn language server does NOT auto-discover `.sln` files — unlike VS Code's C# extension, which searches the workspace and sends solution paths to Roslyn. Without explicit notification, Roslyn sits idle with no project loaded. Fixed by sending `solution/open` notification (same protocol as [roslyn.nvim](https://github.com/seblyng/roslyn.nvim)) via `eglot-managed-mode-hook`. Also set `dotnet_enable_automatic_restore: true` so NuGet packages resolve automatically.

#### History

Previously used `csharp-ls` (razzmatazz/csharp-language-server) which was chosen for being lighter weight and actively maintained. Upgraded to Microsoft's Roslyn LSP for better feature parity with VS Code and first-party support.

**Roslyn v5 transport journey (2026-02):** Roslyn v5.0.0 switched default transport from stdio to named pipes. We first built a C# TCP-to-named-pipe bridge (`roslyn-bridge/`) with eglot `:autoport`, but TCP on Windows had IPv6 port-probe issues and unreliable data flow. Discovered that Roslyn v5.0.0 already supports `--stdio` (requested by Neovim's roslyn.nvim maintainer). Switched to direct stdio — eliminated ~200 lines of bridge code and all TCP/IPv6 workarounds.

**Sources:**
- [NuGet: Microsoft.CodeAnalysis.LanguageServer.win-x64](https://www.nuget.org/packages/Microsoft.CodeAnalysis.LanguageServer.win-x64)
- [csharp-ls on GitHub](https://github.com/razzmatazz/csharp-language-server) (previous choice)

### 3. C++ Language Server: clangd

**Choice:** `clangd` (part of LLVM)

**Rationale:**
- Official LLVM project, guaranteed maintenance
- Already installed via setup-doom.ps1 (LLVM package)
- Fast, well-integrated with eglot
- Alternative (ccls) is community-maintained

### 4. Code Navigation: Native xref + Universal CTags

**Choice:** LSP-backed navigation through built-in `xref`, with optional TAGS files.

Windows clarification (2026-12-01): Ctags is not a prerequisite or a doctor check.
The enabled language modules use LSP, and no Ctags module or automatic TAGS
generation is enabled. Retain the shared Ctags configuration for opt-in usage;
existing TAGS files can still be consumed by Emacs without a Ctags executable.

**Rationale:**
- **Zero dependencies** - xref is built into Emacs since v25
- **40+ years battle-tested** - TAGS format is the Emacs standard since the 1980s
- `M-.` (jump to definition), `M-,` (go back), `M-?` (find references) work natively
- Single TAGS file at project root covers all languages
- Universal Ctags is a separate, optional tool for generating TAGS files.

#### Journey & Alternatives Considered

**Attempt 1: Citre + Universal Ctags (rejected)**
- Citre is a modern ctags frontend from the Universal Ctags organization
- Provides `citre-jump`, fuzzy symbol search, xref integration
- **Problem:** Added package complexity for features we didn't need
- xref handles TAGS natively - Citre was redundant
- Decided to try something even simpler

**Attempt 2: ggtags + GNU Global (rejected)**
- GNU Global is a mature source code tagging system
- ggtags provides Emacs frontend with good xref integration
- **Problems on Windows:**
  - Requires Chocolatey for GNU Global installation
  - Requires Pygments Python package for multi-language support
  - Needs GTAGSLABEL environment variable set to "native-pygments"
  - More moving parts = more maintenance burden
- GNU Global less actively maintained than Universal Ctags
- Decided external dependencies weren't worth it

**Attempt 3: Native xref + Universal Ctags (accepted)**
- Zero packages - just Emacs built-ins + ctags
- Ctags must be installed separately when opting into TAGS generation.
- Required some Doom-specific configuration (see below)

#### Doom Emacs Integration Challenges

Simply using `visit-tags-table` + vanilla xref doesn't work in Doom because:

1. **Doom's `gd` binding uses `+lookup/definition`** - This has its own backend list that doesn't include etags by default. Even with TAGS loaded, `gd` reports "No Xref backend available".

2. **etags backend not in xref-backend-functions** - Need to explicitly add `etags--xref-backend` to `xref-backend-functions`.

3. **TAGS file not auto-loaded** - Emacs doesn't automatically find/load TAGS files. Need hooks to visit TAGS on file open.

#### Windows Path Gotcha

ctags fails silently with absolute paths on Windows:
```bash
# FAILS - produces 0-byte TAGS file
ctags -e -R -f "c:/project/TAGS" "c:/project/"

# WORKS - use relative paths with default-directory
cd c:/project && ctags -e -R -f TAGS .
```

In Elisp, set `default-directory` and use relative paths:
```elisp
(let ((default-directory root))
  (compile "ctags -e -R -f TAGS ."))
```

#### Final Implementation (config.el)

```elisp
;; Generate TAGS at project root (Windows-safe)
(defun my/create-tags ()
  (interactive)
  (let* ((root (or (projectile-project-root) default-directory))
         (default-directory root)
         (tags-file (expand-file-name "TAGS" root)))
    (compile "ctags -e -R -f TAGS .")  ; relative paths work on Windows
    (add-hook 'compilation-finish-functions
              (lambda (_buf _status)
                (when (file-exists-p tags-file)
                  (visit-tags-table tags-file)))
              nil t)))

;; Auto-visit TAGS file when found in project
(defun my/visit-project-tags ()
  (when-let* ((root (projectile-project-root))
              (tags-file (expand-file-name "TAGS" root))
              ((file-exists-p tags-file)))
    (visit-tags-table tags-file t)))

(add-hook 'find-file-hook #'my/visit-project-tags)

;; Add etags to xref backends
(after! xref
  (add-to-list 'xref-backend-functions #'etags--xref-backend t))

;; Bind gd to Doom's +lookup (eglot -> etags -> other backends)
(after! evil
  (map! :map prog-mode-map
        :n "gd" #'+lookup/definition    ; eglot -> etags -> other backends
        :n "gD" #'xref-find-definitions)) ; direct xref (always uses etags)
```

#### Keybindings

| Key | Action | Function |
|-----|--------|----------|
| `gd` | Jump to definition (eglot -> etags) | `+lookup/definition` |
| `gD` | Direct xref (etags only) | `xref-find-definitions` |
| `M-.` | Jump to definition | `xref-find-definitions` |
| `M-,` | Go back | `xref-go-back` |
| `M-?` | Find references | `xref-find-references` |
| `SPC c t` | Create/update TAGS | `my/create-tags` |

### 5. Eshell Packages

| Package | Maintainer | Last Activity | Rationale |
|---------|-----------|---------------|-----------|
| eshell-syntax-highlighting | akreisher | Active | Fish-style highlighting, widely used |
| eshell-git-prompt | xuchunyang | Stable | Git branch in prompt, simple |

**Note:** Avoided eshell-prompt-extras (less active) in favor of eshell-git-prompt.

### 6. PowerShell: powershell.el

**Choice:** `powershell.el` (jschaf/powershell.el)

**Rationale:**
- Dedicated major mode for PowerShell
- Syntax highlighting, execution support
- Can integrate with pwsh-ls for LSP if desired

### 7. EPUB reading (2026-12-02)

Use EMuReader on macOS for EPUB rendering through MuPDF, which retains more of
the book's layout and styling than Nov's HTML-to-text display. Pin its source
and build its native module during Doom sync. The macOS installer installs GCC,
GNU Make, and MuPDF before that sync. Limit its automatic file association to
EPUB, so existing PDF and office-file handlers remain in control.
Patch the pinned native module at build time to cache only the visible page and
its immediate neighbors, with the visible page submitted first. Disable
automatic EPUB reloads and refit after a settled window resize, avoiding a
full document reload or repeated rendering during frame changes.

EMuReader is the only configured EPUB reader; do not install Nov as a fallback.
Linux and Windows do not gain EMuReader's native dependencies through this
decision and have no managed in-Emacs EPUB reader. Use an external reader there
until a native-module provisioning path is supported.


## Consequences

- C# uses Microsoft's Roslyn LSP (installed via `scripts\install-roslyn-lsp.ps1`)
- Language tooling choices otherwise favor GNU/official project maintenance over feature-rich
  community alternatives
- Code navigation: LSP provides go-to-definition; ctags (`SPC c t`) remains as fallback

## Tool Installation Commands

```powershell
# Universal CTags - comes with LLVM (already installed via setup script)
# Or install standalone: winget install UniversalCtags.Ctags

# C++ clangd - comes with LLVM (already installed via setup script)

# C# Roslyn LSP (same server as VS Code)
.\scripts\install-roslyn-lsp.ps1

# YAML language server
npm install -g yaml-language-server
```

## Revision 2026-08-03: eglot → lsp-mode

`config/doom/init.el` declares bare `lsp` (no `+eglot`), and `lsp-mode` + `lsp-ui` are what is
actually built in straight — `consult-eglot` is not. Section 1 above has been corrected to
match. Rationale: staying on Doom's default is the better long-term-support bet, and
`:lang python +pyright` is gated on `:tools lsp -eglot`.

**Still stale, not yet reconciled:** the Roslyn subsections below section 1 describe
eglot-specific code (`eglot-workspace-configuration`, the `solution/open` notification via
`eglot-managed-mode-hook`, the `eglot--uri-path-allowed-chars` colon fix) and an
eglot-function keybinding table. Only the colon fix still exists in the repo, in
`config/doom/config-windows.el`. The rest was dropped in the migration and Doom's `lsp-csharp`
client now handles project discovery. That section needs a rewrite against the lsp-mode
reality before it is trusted.
