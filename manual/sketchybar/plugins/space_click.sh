#!/usr/bin/env bash

# Click handler for workspace indicators: switches AeroSpace to the clicked
# workspace. The workspace id is derived from the item name ("space.<sid>").

command -v aerospace >/dev/null 2>&1 || exit 0

sid="${NAME#space.}"
[ -n "$sid" ] && aerospace workspace "$sid"