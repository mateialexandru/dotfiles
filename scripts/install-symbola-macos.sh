#!/usr/bin/env bash
# Install Fedora's redistributable Symbola 10.24 for the current macOS user.
set -euo pipefail

FONT_DIR="$HOME/Library/Fonts"
FONT_PATH="$FONT_DIR/Symbola.ttf"
RPM_URL="https://kojipkgs.fedoraproject.org/packages/gdouros-symbola-fonts/10.24/19.fc44/noarch/gdouros-symbola-fonts-10.24-19.fc44.noarch.rpm"
FONT_SHA256="c64c53ce724726c95b2075f59ee5ada35790769b1a4dafd3bc98b5c6c0be50cd"

if [[ -f "$FONT_PATH" ]] || { command -v fc-match >/dev/null 2>&1 &&
    [[ "$(fc-match -f '%{family}' Symbola)" == "Symbola" ]]; }; then
    echo "=> Symbola already installed — skipping."
    exit 0
fi

WORK_DIR="$(mktemp -d)"
trap 'rm -rf "$WORK_DIR"' EXIT
curl -fsSL --max-time 90 -o "$WORK_DIR/symbola.rpm" "$RPM_URL"
bsdtar -xOf "$WORK_DIR/symbola.rpm" \
    ./usr/share/fonts/gdouros-symbola/Symbola.ttf >"$WORK_DIR/Symbola.ttf"
[[ -s "$WORK_DIR/Symbola.ttf" ]] || { echo "Symbola.ttf missing from package" >&2; exit 1; }
ACTUAL_SHA256="$(shasum -a 256 "$WORK_DIR/Symbola.ttf" | cut -d ' ' -f 1)"
if [[ "$ACTUAL_SHA256" != "$FONT_SHA256" ]]; then
    echo "Symbola font checksum mismatch" >&2
    exit 1
fi
mkdir -p "$FONT_DIR"
mv "$WORK_DIR/Symbola.ttf" "$FONT_PATH"
echo "=> Installed Symbola 10.24 in $FONT_DIR."
