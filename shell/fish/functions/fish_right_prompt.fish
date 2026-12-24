function fish_right_prompt
    set -l cmd_status $status
    if test $cmd_status -ne 0
        echo -n (set_color red)"✘ $cmd_status"
    end

    # perf: read `.git` with builtins, since every git call delays the prompt by about 5ms
    set -l dir $PWD
    while not test -e "$dir/.git"
        if contains -- "$dir" / ''
            set_color normal
            return
        end
        set dir (path dirname -- $dir)
    end

    set -l git_dir "$dir/.git"
    if test -f "$git_dir"
        # worktrees and submodules have a file with `gitdir: <path>`, which may be relative
        read -l line <"$git_dir"
        set git_dir (string replace 'gitdir: ' '' -- $line)
        string match -q '/*' -- $git_dir; or set git_dir "$dir/$git_dir"
    end

    if test -r "$git_dir/HEAD"
        read -l head <"$git_dir/HEAD"
        if set -l branch (string replace -f 'ref: refs/heads/' '' -- $head)
            echo -n (set_color -o green)" $branch"
        else
            echo -n (set_color -o brmagenta)" "(string sub -l 7 -- $head)
        end
    end

    set_color normal
end
