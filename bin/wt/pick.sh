#!/bin/sh
# The worktree picker in a tmux popup: pick.sh CLIENT WINDOW DAEMON_PID ROWS_DIR, the window it was opened from.
# C-l shows the window of the row behind the popup. Cancelling returns to the original one.
# perf: in sh, over rows the sidebar's daemon keeps ready (pick.ts), so that the popup is not empty at first.

client=$1 origin=$2 daemon=$3 rows=$4/$2 here=${0%/*}
export SHELL=/bin/sh

# The hook that acknowledges agents in visited windows ignores the ones passed by while this runs
tmux set -g @wt_pick_pid $$ &

if ! { [ -n "$daemon" ] && kill -0 "$daemon" 2>/dev/null && [ -r "$rows" ]; }; then
  rows=$(mktemp)
  trap 'rm -f "$rows" "$rows.new"' EXIT
  "$here/pick.ts" "$origin" >"$rows"
else
  cat "$rows.picture"
fi

tab=$(printf '\t')
choice=$(
  # --sync: without it the first frame is sometimes empty
  # perf: fzf waits 100 ms after ESC for the rest of a key sequence, which tmux always sends in one piece
  ESCDELAY=0 fzf --sync --no-sort --ansi --reverse --delimiter="$tab" --with-nth=4 --header-lines=1 --cycle --track --id-nth=1,2 \
    --prompt='  ' --pointer=▌ --gutter=' ' --info=inline-right --highlight-line --no-separator \
    --color='light,fg+:-1,bg+:#dcefe6,gutter:-1,pointer:#469c76,prompt:#469c76,header:#888888' \
    --bind='ctrl-f:page-down,ctrl-b:page-up' \
    --bind="ctrl-l:execute-silent:w={2}; tmux switch-client -c '$client' -t \"\${w:-$origin}\"" \
    --bind="load:unbind(load)+bg-transform('$here/pick.ts' --refresh '$origin' '$rows')+bg-transform('$here/pick.ts' --prs '$origin' '$rows')" <"$rows"
)
path=${choice%%"$tab"*}
window=${choice#*"$tab"}
window=${window%%"$tab"*}

if [ -z "$choice" ]; then
  tmux switch-client -c "$client" -t "$origin" \; set -gu @wt_pick_pid
elif [ -n "$window" ]; then
  tmux switch-client -c "$client" -t "$window" \; set -gu @wt_pick_pid
  "$here/../../tool/claude/hooks/tmux-agent.sh" ack "$window"
else
  tmux switch-client -c "$client" -t "$origin" \; new-window -a -t "$origin" -c "$path" \; set -gu @wt_pick_pid
fi
