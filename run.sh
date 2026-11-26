#!/bin/bash
# Run the bot with a 10 GB process-wide heap cap.
# (Per-step allocation cap is enforced inside the image pipeline; see
#  Bot.Image.Pipeline.perStepBytes. Other actions use the smaller default
#  budget in Main.runWithBounds.)
set -euo pipefail

# DNS settle: systemd's network-online.target sometimes reports "ready" before
# the resolver is actually usable, which makes the bot crash at startup with
# "Name or service not known". Skip the sleep for interactive runs (terminal
# attached to stdin), the resolver is already up by the time a human types
# ./run.sh, and 10s per iteration is painful during development.
if [[ ! -t 0 ]]; then
  sleep 10
fi

stack build

exec stack exec discordBot-exe -- +RTS -M10G -RTS
