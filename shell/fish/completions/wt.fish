complete -c wt -f
complete -c wt -n 'test (count (commandline -xpc)) -eq 1' -s d -d 'Delete worktree, keep unmerged branch'
complete -c wt -n 'test (count (commandline -xpc)) -eq 1' -s D -d 'Force-delete worktree and branch'
complete -c wt -n '__fish_seen_argument -s d -s D; and __fish_is_nth_token 1' \
    -a '(__wt_list | tail -n +2 | string replace -r "^(.*)\t(.+)\$" "\$2\t\$1")'
complete -c wt -n 'not __fish_seen_argument -s d -s D; and __fish_is_nth_token 1' \
    -a '(git for-each-ref --format="%(refname:lstrip=2)" refs/heads 2>/dev/null; git for-each-ref --format="%(refname:lstrip=3)" refs/remotes 2>/dev/null | string match -v HEAD)'
complete -c wt -n 'not __fish_seen_argument -s d -s D; and __fish_is_nth_token 2' \
    -a '(git for-each-ref --format="%(refname:short)" refs/heads refs/remotes refs/tags 2>/dev/null)'
