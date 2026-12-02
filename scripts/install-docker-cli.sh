#!/usr/bin/env bash
# Install the Docker client and make Homebrew's Compose plugin discoverable.
# This intentionally installs no local Docker daemon or Docker Desktop.
set -euo pipefail

if ! command -v brew >/dev/null 2>&1; then
  echo "Homebrew is required to install the Docker client." >&2
  exit 1
fi

brew install docker docker-compose

if ! command -v jq >/dev/null 2>&1; then
  echo "jq is required to preserve and update ~/.docker/config.json." >&2
  exit 1
fi

DOCKER_DIR="${DOCKER_CONFIG:-$HOME/.docker}"
CONFIG="$DOCKER_DIR/config.json"
PLUGIN_DIR="$(brew --prefix)/lib/docker/cli-plugins"
mkdir -p "$DOCKER_DIR"
chmod 700 "$DOCKER_DIR"

if [[ -e "$CONFIG" ]] && ! jq -e 'type == "object"' "$CONFIG" >/dev/null 2>&1; then
  echo "$CONFIG is not a valid JSON object; refusing to overwrite it." >&2
  exit 1
fi

TMP="$(mktemp "$DOCKER_DIR/config.json.XXXXXX")"
trap 'rm -f "$TMP"' EXIT

if [[ -e "$CONFIG" ]]; then
  jq --arg directory "$PLUGIN_DIR" \
    '.cliPluginsExtraDirs = ((.cliPluginsExtraDirs // []) | if index($directory) == null then . + [$directory] else . end)' \
    "$CONFIG" >"$TMP"
else
  jq -n --arg directory "$PLUGIN_DIR" \
    '{cliPluginsExtraDirs: [$directory]}' >"$TMP"
fi

chmod 600 "$TMP"
mv "$TMP" "$CONFIG"
trap - EXIT

docker --version
docker compose version

echo "Docker client ready. No local daemon was installed."
