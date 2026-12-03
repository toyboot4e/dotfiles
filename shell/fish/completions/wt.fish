complete -c wt -f -a '(git for-each-ref --format="%(refname:short)" refs/heads 2>/dev/null)'
