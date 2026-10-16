#!/usr/bin/env bash

# CPU usage (user + sys) + Stats-style timeseries graph.
# Runs every `update_freq` seconds; pushes a 0..1 value into cpu.graph.

source "${CONFIG_DIR:-$HOME/.config/sketchybar}/colors.sh"

VAL=$(top -l 1 | awk '/^CPU usage/ { gsub("%", "", $3); gsub("%", "", $5); printf "%.2f %.0f", ($3 + $5) / 100, $3 + $5 }')
PCT=${VAL##* }
case "$PCT" in ''|*[!0-9]*) PCT=0; VAL="0.00 0" ;; esac

COLOR="$GREEN"
if [ "$PCT" -ge 70 ]; then
  COLOR="$RED"
elif [ "$PCT" -ge 40 ]; then
  COLOR="$YELLOW"
fi

sketchybar --set "${NAME:-cpu}" label="${PCT}%" icon.color="$COLOR"
sketchybar --set cpu.graph graph.color="$COLOR" graph.fill_color="0x44${COLOR#0xff}"
sketchybar --push cpu.graph "${VAL%% *}"