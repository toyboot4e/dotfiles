#!/bin/sh
# Moves the focused window by DX DY pixels. Only floating windows stay put: AeroSpace re-lays out tiled ones.

pid=$(aerospace list-windows --focused --format '%{app-pid}') || exit

osascript - "$pid" "$1" "$2" <<'EOF' >/dev/null
on run {pid, dx, dy}
  tell application "System Events" to tell (first process whose unix id is (pid as integer))
    set {x, y} to position of window 1
    set position of window 1 to {x + dx, y + dy}
  end tell
end run
EOF
