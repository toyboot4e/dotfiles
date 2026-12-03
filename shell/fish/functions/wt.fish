# Worktrees live in a `<repo>-ws/` sibling of the main checkout: nested inside it,
# agents climb up into the main tree; under the ghq root, `ghq list` still finds them.
function wt --description 'Create a git worktree under <repo>-ws/, or pick one and cd to it'
    set -l worktrees (git worktree list --porcelain 2>/dev/null | string replace -rf '^worktree ' '')
    if test (count $worktrees) -eq 0
        echo 'wt: not in a git repository' >&2
        return 1
    end

    if test (count $argv) -eq 0
        set -l parent (path dirname $worktrees[1])/
        set -l dir (for w in $worktrees; printf '%s\t%s\n' (string replace -- $parent '' $w) $w; end \
            | fzf --layout=reverse --delimiter='\t' --with-nth=1 \
            --preview 'git -C {2} status -sb; echo; git -C {2} log --oneline --color=always -15' \
            | string split -f2 \t)
        and cd $dir
        return
    end

    set -l main $worktrees[1]
    set -l branch $argv[1]
    set -l dir $main-ws/(string replace -a / - -- $branch)
    if git -C $main show-ref --verify --quiet refs/heads/$branch
        git -C $main worktree add $dir $branch
    else if test (count $argv) -eq 1; and test -n "$(git -C $main for-each-ref --count=1 "refs/remotes/*/$branch")"
        # git DWIMs this into a local branch tracking <remote>/<branch>
        git -C $main worktree add $dir $branch
    else
        git -C $main worktree add -b $branch $dir $argv[2..]
    end
    and cd $dir
end
