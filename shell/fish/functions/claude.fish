# Not defining the function elsewhere lets fish fall through to the `claude` on PATH
# A top-level `return` here would also return from the function that triggered the autoload
if test (uname) = Darwin
    function claude --wraps claude --description 'Upgrade the claude-code@latest cask when outdated, then run claude'
        set -l bin /opt/homebrew/bin/claude
        if test -L $bin
            set -l installed (path basename (path dirname (path resolve $bin)))
            # Ask the API directly: brew's local cask index can lag by minutes, and `brew outdated` is slow
            set -l latest (curl -fsS --max-time 1 https://formulae.brew.sh/api/cask/claude-code@latest.json 2>/dev/null \
                | string match -rg '"version":"([^"]+)"')
            if test -n "$latest" -a "$latest" != "$installed"
                echo "claude: $installed -> $latest" >&2
                HOMEBREW_API_AUTO_UPDATE_SECS=0 brew upgrade --cask claude-code@latest
            end
        end
        command claude $argv
    end
end
