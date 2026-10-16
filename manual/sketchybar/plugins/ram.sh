#!/usr/bin/env bash

# RAM usage % + Stats-style timeseries graph. "Used" as Activity Monitor counts
# it (total minus free/cached). Runs every `update_freq` seconds.
# Clicking the RAM widget toggles its details popup (ram_popup.sh);
# switching workspaces dismisses the popup.

source "${CONFIG_DIR:-$HOME/.config/sketchybar}/colors.sh"

case "$SENDER" in
  mouse.clicked)
    "${CONFIG_DIR:-$HOME/.config/sketchybar}/plugins/ram_popup.sh"
    exit 0
    ;;
  aerospace_workspace_change)
    sketchybar --set ram popup.drawing=off
    exit 0
    ;;
esac

PAGE=$(pagesize)
VM=$(vm_stat)
FREE_P=$(printf '%s' "$VM" | awk '/Pages free/ {gsub("\\.", "", $NF); print $NF}')
INACT_P=$(printf '%s' "$VM" | awk '/Pages inactive/ {gsub("\\.", "", $NF); print $NF}')
PURG_P=$(printf '%s' "$VM" | awk '/Pages purgeable/ {gsub("\\.", "", $NF); print $NF}')
SPEC_P=$(printf '%s' "$VM" | awk '/Pages speculative/ {gsub("\\.", "", $NF); print $NF}')
TOTAL_B=$(sysctl -n hw.memsize)

: "${FREE_P:=0}" "${INACT_P:=0}" "${PURG_P:=0}" "${SPEC_P:=0}"
AVAIL_B=$(( (FREE_P + INACT_P + PURG_P + SPEC_P) * PAGE ))
PCT=$(( (TOTAL_B - AVAIL_B) * 100 / TOTAL_B ))

COLOR="$GREEN"
if [ "$PCT" -ge 90 ]; then
  COLOR="$RED"
elif [ "$PCT" -ge 75 ]; then
  COLOR="$YELLOW"
fi

sketchybar --set "${NAME:-ram}" label="${PCT}%" icon.color="$COLOR"
sketchybar --set ram.graph graph.color="$COLOR" graph.fill_color="0x44${COLOR#0xff}"
sketchybar --push ram.graph "$(awk -v p="$PCT" 'BEGIN { printf "%.2f", p / 100 }')"