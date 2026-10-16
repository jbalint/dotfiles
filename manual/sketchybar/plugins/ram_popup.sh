#!/usr/bin/env bash

# Toggles the RAM details popup (attached to the `ram` item) and refreshes
# its numbers at click time.

source "${CONFIG_DIR:-$HOME/.config/sketchybar}/colors.sh"

PAGE=$(pagesize)
VM=$(vm_stat)
p() { printf '%s' "$VM" | awk -v pat="$1" '$0 ~ pat {gsub("\\.", "", $NF); print $NF}'; }
FREE_P=$(p "Pages free")
INACT_P=$(p "Pages inactive")
PURG_P=$(p "Pages purgeable")
SPEC_P=$(p "Pages speculative")
WIRED_P=$(p "Pages wired down")
COMP_P=$(p "Pages occupied by compressor")
: "${FREE_P:=0}" "${INACT_P:=0}" "${PURG_P:=0}" "${SPEC_P:=0}" "${WIRED_P:=0}" "${COMP_P:=0}"

TOTAL_B=$(sysctl -n hw.memsize)
AVAIL_B=$(( (FREE_P + INACT_P + PURG_P + SPEC_P) * PAGE ))
USED_B=$(( TOTAL_B - AVAIL_B ))
PCT=$(( USED_B * 100 / TOTAL_B ))

gb() { awk -v b="$1" 'BEGIN { printf "%5.1f", b / 1073741824 }'; }

sketchybar --set ram_popup.used label="$(printf '%-11s%s GB (%d%%)' 'Used' "$(gb "$USED_B")" "$PCT")"
sketchybar --set ram_popup.wired label="$(printf '%-11s%s GB' 'Wired' "$(gb $((WIRED_P * PAGE)))")"
sketchybar --set ram_popup.compressed label="$(printf '%-11s%s GB' 'Compressed' "$(gb $((COMP_P * PAGE)))")"
sketchybar --set ram_popup.free label="$(printf '%-11s%s GB' 'Free' "$(gb "$AVAIL_B")")"

# Top 3 processes by memory footprint
i=1
ps -A -m -o rss=,comm= 2>/dev/null | head -3 | while IFS= read -r line; do
  rss=${line%% *}
  comm=${line#* }
  name=$(basename "$comm" | cut -c1-11)
  sketchybar --set "ram_popup.top$i" label="$(printf '%-11s%s GB' "$name" "$(awk -v k="$rss" 'BEGIN { printf "%5.1f", k / 1048576 }')")"
  i=$(( i + 1 ))
done

sketchybar --set ram popup.drawing=toggle