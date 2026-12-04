# `nr --completion` detects the agent first, which prompts on stdin when there is no lockfile
function __nr_scripts
    set -l dir (pwd)
    while test "$dir" != /
        if test -f $dir/package.json
            jq -r '.scripts // {} | to_entries[] | "\(.key)\t\(.value)"' $dir/package.json 2>/dev/null
            return
        end
        set dir (path dirname $dir)
    end
end

complete -c nr -f -n __fish_is_first_arg -a '(__nr_scripts)'
complete -c nr -n 'not __fish_is_first_arg' -F
