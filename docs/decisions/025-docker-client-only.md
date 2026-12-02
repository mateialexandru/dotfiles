# ADR-025: Client-only Docker tooling

**Status:** Accepted
**Date:** 2026-11-26

## Context

Doom's Docker dashboard and local Compose definitions need the Docker CLI, but this
workstation does not need a local container VM. Docker Desktop would add a daemon,
GUI, licensing surface, and resource overhead when workloads already run on remote
Linux hosts.

Homebrew packages Docker Compose separately as a CLI plugin. Docker does not find
that plugin unless Homebrew's plugin directory is present in
`~/.docker/config.json`.

Remote hosts, context names, and tailnet identities are private machine state and
must not enter this public repository.

## Decision

Install Homebrew's `docker` and `docker-compose` formulae through
`scripts/install-docker-cli.sh`. Merge Homebrew's CLI plugin directory into the
existing Docker configuration without replacing other keys.

Install no local daemon or Docker Desktop. Private layers may create SSH-backed
Docker contexts and select one for `docker.el` or command-line use.

## Consequences

- `docker compose` and Doom's built-in Docker dashboard are available on macOS and
  Linux after installation.
- Commands that use the default context fail unless a daemon or remote context has
  been configured separately; this is intentional.
- Re-running the installer preserves credentials, context selection, and unrelated
  Docker client settings.
- The public desired state contains no remote hostname, username, service, or
  tailnet information.
