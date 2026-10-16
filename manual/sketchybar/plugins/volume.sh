#!/usr/bin/env bash

# Output volume. `volume_change` events provide $INFO = 0..100.

source "${CONFIG_DIR:-$HOME/.config/sketchybar}/colors.sh"
source "${CONFIG_DIR:-$HOME/.config/sketchybar}/icons.sh"

VOL="$INFO"
MUTED=0
if [ -z "$VOL" ]; then
  # Fallback for the initial run: read the current volume via osascript
  SETTINGS=$(osascript -e 'get volume settings' 2>/dev/null)
  VOL=$(printf '%s' "$SETTINGS" | grep -Eo 'output volume:[0-9]+' | grep -Eo '[0-9]+')
  MUTED=$(printf '%s' "$SETTINGS" | grep -c 'output muted:true')
fi
case "$VOL" in ''|*[!0-9]*) VOL=50 ;; esac

if [ "$MUTED" = "1" ] || [ "$VOL" -eq 0 ]; then
  ICON="$ICON_VOL_0"
elif [ "$VOL" -le 50 ]; then
  ICON="$ICON_VOL_LOW"
else
  ICON="$ICON_VOL_HIGH"
fi

sketchybar --set "${NAME:-volume}" icon="$ICON" label="${VOL}%"