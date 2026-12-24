# ~/.config/fish/config.fish

# Homebrew, before interactive.fish since `_alias` skips commands missing from PATH
if test -f /opt/homebrew/bin/brew
    _source_init /opt/homebrew/bin/brew shellenv fish
end

status --is-interactive; and source ~/dotfiles/shell/fish/interactive.fish

# `ghcup`
set -q GHCUP_INSTALL_BASE_PREFIX[1]; or set GHCUP_INSTALL_BASE_PREFIX $HOME
set -gx PATH $HOME/.cabal/bin $HOME/.ghcup/bin $PATH # ghcup-env

if command -sq direnv
    _source_init direnv hook fish
end

# `home-manager` session variables
# <https://rycee.gitlab.io/home-manager/index.html#_why_are_the_session_variables_not_set>

# nix profile
if test -f "$HOME/.nix-profile/etc/profile.d/hm-session-vars.sh"
    fenv source "$HOME/.nix-profile/etc/profile.d/hm-session-vars.sh" >/dev/null
end

# bun
# set --export BUN_INSTALL "$HOME/.bun"
# set --export PATH $BUN_INSTALL/bin $PATH

# vite-plus
# source "$HOME/.vite-plus/env.fish"

# mise (installed by `curl https://mise.run | sh`)
fish_add_path --global $HOME/.local/bin
fish_add_path --global $HOME/dotfiles/bin
if command -sq mise
    mise activate fish | source
end
