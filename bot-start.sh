#!/bin/bash
# Build first so the service starts a fresh binary, then hand the bot back to systemd.
set -euo pipefail
cd "$(dirname "$0")"
stack build
exec systemctl --user start discordbot.service
