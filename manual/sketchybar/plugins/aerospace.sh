#!/usr/bin/env bash

# Renders one AeroSpace workspace indicator. Sketchybar runs this script once
# per space.* item whenever the workspace changes:
#   $NAME              = item name ("space.<sid>")
#   $FOCUSED_WORKSPACE = currently focused workspace (from the event trigger)

source "${CONFIG_DIR:-$HOME/.config/sketchybar}/colors.sh"

command -v aerospace >/dev/null 2>&1 || exit 0

# Workspace id: explicit $1 for manual runs, otherwise derived from $NAME
sid="${1:-${NAME#space.}}"
[ -z "$sid" ] && exit 0

if [ "$sid" = "${FOCUSED_WORKSPACE:-}" ]; then
  # Focused: highlighted pill
  sketchybar --set "space.$sid" \
             background.drawing=on \
             background.color="$ACCENT" \
             icon.color="$BG"
else
  COUNT=$(aerospace list-windows --workspace "$sid" --count 2>/dev/null)
  if [ -n "$COUNT" ] && [ "$COUNT" != "0" ]; then
    # Has windows: bright text, no pill
    sketchybar --set "space.$sid" \
               background.drawing=off \
               icon.color="$FG"
  else
    # Empty: hidden
    sketchybar --set "space.$sid" \
               background.drawing=off \
               icon.color="$GREY"
  fi
fi