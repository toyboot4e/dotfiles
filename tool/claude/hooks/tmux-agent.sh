#!/usr/bin/env bash
# Marks the agent's tmux pane with @agent = busy | done | wait; gen.ts aggregates panes per window tab.
# @agent_at, the time of the latest notification or start of work, stays once the mark is seen (bin/wt/pick.ts, wt.el).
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
  # wt-pick shows windows in passing and acknowledges the chosen one itself
  picker=$(tmux showenv -gh WT_PICK_PID 2>/dev/null)
  picker=${picker#*=}
  [ -n "$picker" ] && kill -0 "$picker" 2>/dev/null && exit 0
  for pane in $(tmux list-panes -t "$2" -F '#{?#{m/r:^(done|wait)$,#{@agent}},#{pane_id},}' 2>/dev/null); do
    tmux set -pu -t "$pane" @agent
    flash "$pane"
  done
  exit 0
fi

# Claude in a terminal of Emacs (editor/emacs-leaf/packages/wt.el)
if [ -n "$WT_AGENT_FILE" ]; then
  cat >/dev/null
  case $1 in
    # wt.el takes the time of the file for that of the change, and busy comes with every tool call
    busy) [ "$(cat "$WT_AGENT_FILE" 2>/dev/null)" = busy ] || echo busy >"$WT_AGENT_FILE" ;;
    done | wait) echo "$1" >"$WT_AGENT_FILE" ;;
    idle) [ "$(cat "$WT_AGENT_FILE" 2>/dev/null)" = busy ] && rm -f "$WT_AGENT_FILE" ;;
    clear) rm -f "$WT_AGENT_FILE" ;;
  esac
  exit 0
fi

[ -n "$TMUX_PANE" ] || exit 0
cat >/dev/null

state=$1
target=(-t "$TMUX_PANE")
now=${EPOCHSECONDS:-$(date +%s)}

# A client showing the pane's window counts only while the terminal app has focus; else client-focus-in acks later
watched() {
  local window
  window=$(tmux display -p "${target[@]}" '#{window_id}')
  tmux list-clients -F "#{?#{&&:#{m:*focused*,#{client_flags}},#{==:#{window_id},$window}},1,}" | grep -q 1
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
    tmux set -pF "${target[@]}" @agent_at "#{?#{&&:#{==:#{@agent},busy},#{@agent_at}},#{@agent_at},$now}" \; \
      set -p "${target[@]}" @agent busy \; set -p "${target[@]}" window-style "$busy_style"
    ;;
  done | wait)
    tmux set -p "${target[@]}" @agent_at "$now"
    if watched; then
      tmux set -pu "${target[@]}" @agent
      flash "$TMUX_PANE"
    else
      tmux set -p "${target[@]}" @agent "$state" \; set -pu "${target[@]}" window-style
    fi
    if [ "$state" = "done" ]; then chime Hero; else chime Sosumi; fi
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
