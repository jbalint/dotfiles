#!/usr/bin/env bash

# Clock (ISO date + time, e.g. 2026-10-15 15:30).
# Runs every `update_freq` seconds (30 in sketchybarrc).

sketchybar --set "${NAME:-clock}" label="$(date +'%Y-%m-%d %H:%M')"