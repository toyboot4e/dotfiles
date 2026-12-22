complete -c wt -f
complete -c wt -n 'test (count (commandline -xpc)) -eq 1' -s d -d 'Delete worktree, keep unmerged branch'
complete -c wt -n 'test (count (commandline -xpc)) -eq 1' -s D -d 'Force-delete worktree and branch'
complete -c wt -n 'test (count (commandline -xpc)) -eq 1' -s m -d 'List worktrees with a merged pull request'
complete -c wt -n '__fish_seen_argument -s m; and test (count (commandline -xpc)) -eq 2' -s d -d 'Pick which to delete'
complete -c wt -n '__fish_seen_argument -s m; and test (count (commandline -xpc)) -eq 2' -s a -d 'Delete them all'
complete -c wt -n 'test (count (commandline -xpc)) -eq 1' -s s -d 'Sync wt.copy files from main into this worktree'
complete -c wt -n 'test (count (commandline -xpc)) -eq 1' -s u -d 'Upload newer wt.copy files to main and every worktree'
complete -c wt -n '__fish_seen_argument -s s; and test (count (commandline -xpc)) -eq 2' -s a -d 'Sync into every worktree'
complete -c wt -n '__fish_seen_argument -s d -s D; and not __fish_seen_argument -s m; and __fish_is_nth_token 1' -a '(wt-core --linked 2>/dev/null)'
complete -c wt -n 'not __fish_seen_argument -s d -s D -s m -s s -s u; and __fish_is_nth_token 1' \
    -a '(git for-each-ref --format="%(refname:lstrip=2)" refs/heads 2>/dev/null; git for-each-ref --format="%(refname:lstrip=3)" refs/remotes 2>/dev/null | string match -v HEAD)'
complete -c wt -n 'not __fish_seen_argument -s d -s D -s m -s s -s u; and __fish_is_nth_token 2' \
    -a '(git for-each-ref --format="%(refname:short)" refs/heads refs/remotes refs/tags 2>/dev/null)'
