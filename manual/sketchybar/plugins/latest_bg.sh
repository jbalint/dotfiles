#!/usr/bin/env bash

# Latest Nightscout BG reading, via ~/sw/dotfiles/scripts/latest-bg.
# Runs every 2 minutes (update_freq=120 in sketchybarrc).

OUT=$("$HOME/sw/dotfiles/scripts/latest-bg" 2>/dev/null | head -1)
sketchybar --set "${NAME:-latest_bg}" label="$OUT"