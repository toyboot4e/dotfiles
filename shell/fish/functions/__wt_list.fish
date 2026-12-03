function __wt_list --description 'Print <path>\t<branch> per worktree, main first; branch is empty when detached'
    set -l dir
    git worktree list --porcelain 2>/dev/null | while read -l line
        switch $line
            case 'worktree *'
                set dir (string sub -s 10 -- $line)
            case 'branch refs/heads/*'
                printf '%s\t%s\n' $dir (string sub -s 19 -- $line)
            case detached
                printf '%s\t\n' $dir
        end
    end
end
