function _source_init --description 'source the output of `tool args..`, cached until the tool changes'
    # mise shims all resolve to the mise binary, which would hide upgrades of the tool itself
    for candidate in (command -sa $argv[1])
        set -l resolved (path resolve $candidate)
        if test (path basename $resolved) != mise
            set -f bin $candidate
            set -f key (string replace -ra '\W' _ -- "$resolved $argv[2..]")_(path mtime $resolved)
            break
        end
    end

    if not set -q bin
        command $argv | source
        return
    end

    set -l dir $HOME/.cache/fish/init
    set -l name (path basename $argv[1])
    set -l cache $dir/$name-$key.fish

    if not test -s $cache
        mkdir -p $dir
        # renamed into place so that a shell starting concurrently never reads a partial file
        set -l tmp $dir/.$name.$fish_pid
        if not $bin $argv[2..] >$tmp; or not test -s $tmp
            command rm -f $tmp
            return 1
        end
        set -l stale $dir/$name-*.fish
        test -n "$stale"; and command rm -f $stale
        command mv -f $tmp $cache
    end

    source $cache
end
