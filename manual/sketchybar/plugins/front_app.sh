#!/usr/bin/env bash

# Shows the frontmost app (icon + name). Triggered by `front_app_switched`.

source "${CONFIG_DIR:-$HOME/.config/sketchybar}/colors.sh"
source "${CONFIG_DIR:-$HOME/.config/sketchybar}/icons.sh"

APP="$INFO"
if [ -z "$APP" ]; then
  # Fallback for the initial run: ask LaunchServices for the front app
  ASN=$(lsappinfo front 2>/dev/null)
  APP=$(lsappinfo info "$ASN" 2>/dev/null | head -1 | sed -E 's/^"([^"]*)".*/\1/')
fi
[ -z "$APP" ] && APP="macOS"

get_app_icon "$APP"

sketchybar --set "${NAME:-front_app}" icon="$ICON" label="$APP"