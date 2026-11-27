#!/usr/bin/env bash

gap=60

# Toggle floating mode
swaymsg 'floating toggle' >/dev/null

# Only resize if the window is now floating
floating=$(swaymsg -t get_tree |
    jq -r 'recurse(.nodes[]?, .floating_nodes[]?) |
           select(.focused == true) | .floating')

if [[ "$floating" == "user_on" || "$floating" == "auto_on" ]]; then
    read -r width height < <(
        swaymsg -t get_workspaces |
            jq -r '.[] | select(.focused) |
                   "\(.rect.width) \(.rect.height)"'
    )

    swaymsg "resize set width $((width - 2 * gap)) px height $((height - 2 * gap)) px, move position center" >/dev/null
fi
