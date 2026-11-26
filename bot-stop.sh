#!/bin/bash
# Stop the bot so you can run ./run.sh manually for development.
# Restart=no in the unit means it stays down until you bot-start.
exec systemctl --user stop discordbot.service
