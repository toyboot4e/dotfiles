# Worktrees live in a `<repo>-ws/` sibling of the main checkout: nested inside it,
# agents climb up into the main tree; under the ghq root, `ghq list` still finds them.
function wt --description 'Create, pick or delete git worktrees under <repo>-ws/'
    set -l list (__wt_list)
    if test (count $list) -eq 0
        echo 'wt: not in a git repository' >&2
        return 1
    end
    set -l worktrees (string split -f1 \t -- $list)
    set -l branches (string split -f2 \t -- $list)
    set -l main $worktrees[1]

    if test (count $argv) -eq 0
        set -l dir (__wt_pick '> ' $main $worktrees); or return
        cd $dir
        return
    end

    if contains -- $argv[1] -d -D
        set -l force
        test $argv[1] = -D; and set force --force

        set -l i
        if set -q argv[2]
            set -l target (string trim -r -c / -- $argv[2])
            for j in (seq 2 (count $worktrees))
                if contains -- $target $branches[$j] (path basename $worktrees[$j]); or test (path resolve $target) = $worktrees[$j]
                    set i $j
                    break
                end
            end
            if test -z "$i"
                echo "wt: no linked worktree matches '$argv[2]'" >&2
                return 1
            end
        else
            if test (count $worktrees) -lt 2
                echo 'wt: no linked worktrees' >&2
                return 1
            end
            set -l dir (__wt_pick 'delete> ' $main $worktrees[2..]); or return
            set i (contains -i -- $dir $worktrees)
        end

        set -l dir $worktrees[$i]
        set -l branch $branches[$i]
        if test $PWD = $dir; or string match -q -- "$dir/*" $PWD
            cd $main
        end
        git -C $main worktree remove $force $dir; or return
        echo "wt: removed $dir"
        test -n "$branch"; or return 0
        if test -n "$force"
            git -C $main branch -D $branch
        else if git -C $main branch -d $branch >/dev/null 2>&1
            echo "wt: deleted branch $branch"
        else
            echo "wt: kept branch $branch (not merged; wt -D to delete)" >&2
        end
        return 0
    end

    set -l branch $argv[1]
    set -l dir $main-ws/(string replace -a / - -- $branch)
    if git -C $main show-ref --verify --quiet refs/heads/$branch
        if set -q argv[2]
            echo "wt: branch $branch already exists; drop the start point to check it out" >&2
            return 1
        end
        git -C $main worktree add $dir $branch
    else if test (count $argv) -eq 1; and test -n "$(git -C $main for-each-ref --count=1 "refs/remotes/*/$branch")"
        # git DWIMs this into a local branch tracking <remote>/<branch>
        git -C $main worktree add $dir $branch
    else
        git -C $main worktree add -b $branch $dir $argv[2..]
    end
    and cd $dir
end

function __wt_pick --argument-names prompt main
    set -l parent (path dirname $main)/
    for w in $argv[3..]
        printf '%s\t%s\n' (string replace -- $parent '' $w) $w
    end | fzf --layout=reverse --delimiter='\t' --with-nth=1 --prompt=$prompt \
        --preview 'git -C {2} status -sb; echo; git -C {2} log --oneline --color=always -15' \
        | string split -f2 \t
end
