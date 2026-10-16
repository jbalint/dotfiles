#!/usr/bin/env bash

# Battery level + charging state. Runs every 2 min and on power source changes.

source "${CONFIG_DIR:-$HOME/.config/sketchybar}/colors.sh"
source "${CONFIG_DIR:-$HOME/.config/sketchybar}/icons.sh"

BATT=$(pmset -g batt 2>/dev/null)
PCT=$(printf '%s' "$BATT" | grep -Eo '[0-9]+%' | head -1 | tr -d '%')
case "$PCT" in ''|*[!0-9]*) PCT=0 ;; esac
CHARGING=$(printf '%s' "$BATT" | grep -c "AC Power")

if [ "$CHARGING" = "1" ]; then
  ICON="$ICON_BOLT"
  COLOR="$GREEN"
elif [ "$PCT" -lt 20 ]; then
  ICON="$ICON_BATT_0"
  COLOR="$RED"
elif [ "$PCT" -lt 40 ]; then
  ICON="$ICON_BATT_25"
  COLOR="$YELLOW"
elif [ "$PCT" -lt 60 ]; then
  ICON="$ICON_BATT_50"
  COLOR="$FG"
elif [ "$PCT" -lt 90 ]; then
  ICON="$ICON_BATT_75"
  COLOR="$FG"
else
  ICON="$ICON_BATT_100"
  COLOR="$FG"
fi

sketchybar --set "${NAME:-battery}" icon="$ICON" icon.color="$COLOR" label="${PCT}%"