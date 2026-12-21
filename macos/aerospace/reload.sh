#!/bin/sh
# Generates aerospace.toml from aerospace.base.toml for the connected monitors and reloads it.
# With a single monitor, s1..s9 would follow 9 and swiping (`workspace next`) would reach them.
# perf: with a single monitor, force assignment is dropped and keys bind straight to workspaces. AeroSpace rebinds
# every force-assigned workspace on each refresh, symbolicating a stack trace per rebind, and ws.sh costs a CLI
# round trip of ~70 ms.

cd "$(dirname "$0")" || exit
monitors=$(aerospace list-monitors --count) || exit

if [ "$monitors" -gt 1 ]; then
  filter=''
else
  filter="/^ *'s[1-9]',\$/d
/^s\{0,1\}[1-9] = '/d
s|'exec-and-forget ~/.config/aerospace/ws.sh focus \([1-9]\)'|'workspace \1'|
s|'exec-and-forget ~/.config/aerospace/ws.sh move \([1-9]\)'|'move-node-to-workspace --focus-follows-window \1'|"
fi

tmp=$(mktemp ./.aerospace.toml.XXXXXX) || exit
trap 'rm -f "$tmp"' EXIT
sed "$filter" aerospace.base.toml > "$tmp" && mv "$tmp" aerospace.toml && aerospace reload-config
