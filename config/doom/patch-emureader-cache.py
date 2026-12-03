#!/usr/bin/env python3
"""Keep EMuReader's pinned native renderer focused on the visible page."""

from pathlib import Path


def replace_once(path: Path, old: str, new: str) -> None:
    source = path.read_text()
    if new in source:
        return
    if source.count(old) != 1:
        raise SystemExit(f"Unexpected EMuReader source in {path}; review the patch")
    path.write_text(source.replace(old, new, 1))


root = Path.cwd() / "render"
replace_once(root / "render-core.h", "#define MAX_CACHE_SIZE 11", "#define MAX_CACHE_SIZE 3")
replace_once(
    root / "render-core.c",
    """\tfor (int i = 0; i < MAX_CACHE_SIZE; ++i)
\t\t{
\t\t\tint idx = start + i;
\t\t\tCachedPage *cp = win_state->cache_window[i];
""",
    """\t/* Render the visible page first, then the next and previous pages. */
\tfor (int i = 0; i < MAX_CACHE_SIZE; ++i)
\t\t{
\t\t\tint current_slot = n - start;
\t\t\tint slot = (current_slot + i) % MAX_CACHE_SIZE;
\t\t\tint idx = start + slot;
\t\t\tCachedPage *cp = win_state->cache_window[slot];
""",
)
