#!/bin/sh
# Generates aerospace.toml from aerospace.base.toml for the connected monitors and reloads it.
# With a single monitor, s1..s9 would follow 9 and swiping (`workspace next`) would reach them.

cd "$(dirname "$0")" || exit
monitors=$(aerospace list-monitors --count) || exit

if [ "$monitors" -gt 1 ]; then
  filter=''
else
  filter="/^ *'s[1-9]',\$/d"
fi

tmp=$(mktemp ./.aerospace.toml.XXXXXX) || exit
trap 'rm -f "$tmp"' EXIT
sed "$filter" aerospace.base.toml > "$tmp" && mv "$tmp" aerospace.toml && aerospace reload-config
