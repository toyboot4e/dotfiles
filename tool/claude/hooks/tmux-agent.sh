#!/usr/bin/env bash
# Marks the agent's tmux pane with @agent = busy | done | wait; view.conf aggregates panes per window tab.
#   tmux-agent.sh busy | done | wait | idle | clear  (Claude Code hooks)
#   tmux-agent.sh ack WINDOW                    (tmux hook: flash and drop done/wait in a visited window)

# Tints over the terminal's #fafafa background
busy_style='bg=#edf7f5'
flash_style='bg=#bff0e6'

flash() {
  tmux set -p -t "$1" window-style "$flash_style"
  (sleep 0.3; tmux set -pu -t "$1" window-style) >/dev/null 2>&1 </dev/null &
}

if [ "$1" = ack ]; then
  for pane in $(tmux list-panes -t "$2" -F '#{?#{m/r:^(done|wait)$,#{@agent}},#{pane_id},}' 2>/dev/null); do
    tmux set -pu -t "$pane" @agent
    flash "$pane"
  done
  exit 0
fi

[ -n "$TMUX_PANE" ] || exit 0
cat >/dev/null

state=$1
target=(-t "$TMUX_PANE")

watched() {
  [ "$(tmux display -p "${target[@]}" '#{&&:#{window_active},#{session_attached}}')" = 1 ]
}

chime() {
  if command -v afplay >/dev/null; then
    afplay "/System/Library/Sounds/$1.aiff" >/dev/null 2>&1 &
  else
    printf '\a' >"$(tmux display -p "${target[@]}" '#{pane_tty}')"
  fi
}

case $state in
  busy)
    # Also fired per tool call: turns started without a prompt (resume, task notifications, wakeups) count too
    tmux set -p "${target[@]}" @agent busy \; set -p "${target[@]}" window-style "$busy_style"
    ;;
  done | wait)
    if watched; then
      tmux set -pu "${target[@]}" @agent
      flash "$TMUX_PANE"
      chime Morse
    else
      tmux set -p "${target[@]}" @agent "$state" \; set -pu "${target[@]}" window-style
      if [ "$state" = done ]; then chime Hero; else chime Sosumi; fi
    fi
    ;;
  idle)
    # Esc interrupts fire no hook; idle_prompt (~60 s later) is the first signal, and must not drop an unseen done/wait
    [ "$(tmux show -pv "${target[@]}" @agent 2>/dev/null)" = busy ] || exit 0
    tmux set -pu "${target[@]}" @agent \; set -pu "${target[@]}" window-style
    ;;
  clear)
    tmux set -pu "${target[@]}" @agent \; set -pu "${target[@]}" window-style
    ;;
esac
exit 0
