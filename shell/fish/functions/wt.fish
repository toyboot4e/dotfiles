# Logic lives in bin/wt/wt.ts, linked onto PATH as `wt-core` by home-manager; only cd needs fish
function wt --description 'Create, pick, sync or delete git worktrees under <repo>-ws/'
    set -l dir (wt-core $argv); or return
    test -n "$dir"; and cd $dir
end
