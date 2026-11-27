#!/bin/bash
# Run the bot with a 10 GB process-wide heap cap.
# (Per-step allocation cap is enforced inside the image pipeline; see
#  Bot.Image.Pipeline.perStepBytes. Other actions use the smaller default
#  budget in Main.runWithBounds.)
set -euo pipefail

# systemd's network-online.target can report ready before the resolver works,
# which crashes the bot at startup with "Name or service not known". Wait for a
# lookup to succeed, and after 30 tries start anyway so the error shows.
for _ in {1..30}; do
  getent hosts discord.com >/dev/null && break
  sleep 1
done

stack build

exec stack exec discordBot-exe -- +RTS -M10G -RTS
