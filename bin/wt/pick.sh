#!/bin/sh
# The worktree picker in a tmux popup: pick.sh CLIENT WINDOW DAEMON_PID ROWS_DIR, the window it was opened from.
# C-l shows the window of the row behind the popup. Cancelling returns to the original one.
# perf: in sh, over rows the sidebar's daemon keeps ready (pick.ts), so that the popup is not empty at first.

client=$1 origin=$2 daemon=$3 rows=$4/$2 here=${0%/*}
export SHELL=/bin/sh

if ! { [ -n "$daemon" ] && kill -0 "$daemon" 2>/dev/null && [ -r "$rows" ]; }; then
  rows=$(mktemp)
  trap 'rm -f "$rows" "$rows.new"' EXIT
  "$here/pick.ts" "$origin" >"$rows"
else
  cat "$rows.picture"
  # Of the last time
  rm -f "$rows.new"
fi

# The hook that acknowledges agents in visited windows ignores the ones passed by while this runs.
# In the environment, as setting an option repaints every client
tmux setenv -gh WT_PICK_PID $$ &

tab=$(printf '\t')
choice=$(
  # --sync: without it the first frame is sometimes empty
  # Whatever fzf draws unlike picture() in pick.ts, such as a scrollbar or bold, pops in as it starts
  # --no-clear: else the popup flashes empty before it closes
  # perf: fzf waits 100 ms after ESC for the rest of a key sequence, which tmux always sends in one piece
  # No --track: the cursor would stay on the current window while typing. pick.ts tracks when it moves the rows
  ESCDELAY=0 fzf --sync --no-clear --tiebreak=index --ansi --reverse --delimiter="$tab" --with-nth=4 --header-lines=1 --cycle --id-nth=1,2 \
    --prompt='  ' --pointer=▌ --gutter=' ' --info=inline-right --highlight-line --no-separator --no-scrollbar \
    --color='light,fg+:-1:regular,bg+:#dcefe6,gutter:-1,pointer:#469c76:regular,prompt:#469c76,header:#888888' \
    --bind='change:untrack-current+first,ctrl-f:page-down,ctrl-b:page-up' \
    --bind="ctrl-l:execute-silent:w={2}; tmux switch-client -c '$client' -t \"\${w:-$origin}\"" \
    --bind="load:unbind(load)+bg-transform('$here/pick.ts' --refresh '$origin' '$rows')+bg-transform('$here/pick.ts' --prs '$origin' '$rows')" <"$rows"
)
path=${choice%%"$tab"*}
window=${choice#*"$tab"}
window=${window%%"$tab"*}

if [ -z "$choice" ]; then
  # perf: the popup closes when this script ends, so do not wait for tmux, and let it outlive the popup
  trap '' HUP
  {
    # Switching repaints the screen, even to the window already shown
    [ "$(tmux display -p -c "$client" '#{window_id}')" = "$origin" ] || tmux switch-client -c "$client" -t "$origin"
    tmux setenv -gu WT_PICK_PID
  } >/dev/null 2>&1 &
elif [ -n "$window" ]; then
  tmux switch-client -c "$client" -t "$window" \; setenv -gu WT_PICK_PID
  "$here/../../tool/claude/hooks/tmux-agent.sh" ack "$window"
else
  tmux switch-client -c "$client" -t "$origin" \; new-window -a -t "$origin" -c "$path" \; setenv -gu WT_PICK_PID
fi
