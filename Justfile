# Just a task runner
# <https://github.com/casey/just>

# shows this help message
help:
    @just -l

[private]
alias h := help

# formats every file with treefmt
format:
    nix fmt

[private]
alias fmt := format

# lints and fixes the files changed since origin/main
pr:
    hk fix --pr

# lints and fixes every file
all:
    hk fix --all

# updates channels, flakes and the sources in nvfetcher.toml
update:
    sudo nix-channel --update
    nix flake update
    nix run github:berberman/nvfetcher

[private]
alias up := update

# updates specific flake input
update-input name:
    nix flake update {{name}}

[private]
alias ui := update-input

# tangles the Emacs init.org into init.el and byte-compiles it
tangle:
    emacs --batch -Q -l ob-tangle --eval '(org-babel-tangle-file "editor/emacs-leaf/init.org")'
    cd editor/emacs-leaf && emacs --batch -l early-init.el -l byte-compile-env.el -f batch-byte-compile init.el

[private]
alias t := tangle

# runs every editor/emacs-leaf/test/check-*.ts, four at a time, then benchmarks Emacs startup alone
emacs-check:
    #!/usr/bin/env -S bash -euo pipefail
    printf '%s\n' editor/emacs-leaf/test/check-*.ts | xargs -P 4 -n 1 bash -c '
        code=0
        out=$(bun "$1" 2>&1) || code=$?
        printf "== %s\n%s\n" "$1" "$out"
        exit "$code"
    ' _
    bun editor/emacs-leaf/test/bench-init.ts

[private]
alias b := bench

# picks a benchmark with fzf and runs it
bench:
    #!/usr/bin/env -S bash -euo pipefail
    pick="$(just --list --list-heading '' --list-prefix '' | awk '$1 ~ /bench/ && $1 != "bench"' | fzf --prompt 'bench> ')"
    just "${pick%% *}"

# benchmarks Emacs startup in a terminal
emacs-bench:
    bun editor/emacs-leaf/test/bench-init.ts

# benchmarks how soon Emacs, plain or from an em daemon, shows the buffer it opens in a terminal
emacs-bench-draw:
    bun install --cwd editor/emacs-leaf/test --frozen-lockfile --silent
    bun editor/emacs-leaf/test/bench-draw.ts

# benchmarks how soon LSP is ready for Haskell, Nix and Rust files
emacs-bench-lsp:
    bun editor/emacs-leaf/test/bench-lsp.ts

switch:
    #!/usr/bin/env -S bash -euE
    host="$(whoami)"
    if [ $(uname) = Darwin ] ; then
        sudo nix run nix-darwin --extra-experimental-features 'flakes nix-command' -- switch --flake .#$host --option sandbox false
    else
        sudo nixos-rebuild --flake .#$host switch
    fi
    just sync

[private]
alias sw := switch

# switches NixOS to sway on Wayland; `switch` goes back to i3 on X11
[linux]
switch-wayland:
    sudo nixos-rebuild --flake .#$(whoami)-wayland switch
    just sync

[private]
[linux]
alias sw-wayland := switch-wayland

boot:
    #!/usr/bin/env -S bash -euE
    host="$(whoami)"
    if [ $(uname) = Darwin ] ; then
        echo 'nix-darwin has no boot; use `just switch`' >&2
        exit 1
    else
        sudo nixos-rebuild --flake .#$host boot
    fi

# activates home-manager only (symlinks, etc.) without the system switch
link:
    #!/usr/bin/env -S bash -euE
    host="$(whoami)"
    if [ $(uname) = Darwin ] ; then
        kind=darwinConfigurations
    else
        kind=nixosConfigurations
    fi
    config=".#$kind.$host.config.home-manager"
    out="$(nix build --no-link --print-out-paths "$config.users.$host.home.activationPackage")"
    # Normally exported by the nix-darwin/NixOS activation, which this bypasses
    HOME_MANAGER_BACKUP_EXT="$(nix eval --raw "$config.backupFileExtension")" "$out/activate"

[private]
alias l := link

# pulls live Tree Style Tab and Vimium settings into browser/firefox
firefox-pull profile="":
    node browser/firefox/pull.mts {{quote(profile)}}

# builds and activates home-manager without the system switch, then syncs
user:
    just sync link

[private]
alias u := user

# tangles Emacs init, applies Hex settings on macOS and refreshes idle em daemons; `link` also links home-manager
sync link="":
    #!/usr/bin/env -S bash -euE
    log="$(mktemp)"
    trap 'rm -f "$log"' EXIT
    just tangle > "$log" 2>&1 &
    tangle=$!
    if [ -n {{quote(link)}} ] ; then
        just link
    fi
    if [ $(uname) = Darwin ] ; then
        just hex
    fi
    # The byte-compiler warnings are noise, so the tangle log is shown only on failure
    wait "$tangle" || { cat "$log" >&2 ; exit 1 ; }
    bin/em refresh

[private]
alias sy := sync

# applies tool/hex settings and vocabulary to Hex
[macos]
hex: hex-settings hex-vocabulary

# applies tool/hex/settings.json to Hex
[macos]
hex-settings:
    hex settings apply tool/hex/settings.json

# makes Hex's vocabulary match tool/hex/vocabulary.txt, removing terms the file lacks
[macos]
hex-vocabulary:
    hex start > /dev/null
    bun tool/hex/vocabulary.ts

[private]
[macos]
alias hv := hex-vocabulary

# lists code-sign clones that apps left behind when they did not quit cleanly; `--fix` deletes them
[macos]
doctor *args:
    bun macos/doctor.ts {{args}}

# remove `plover.cfg` to avoid home-manager conflict
rm:
    #!/usr/bin/env -S bash -euE
    if [ $(uname) = Darwin ] ; then
        rm ~/Library/'Application Support'/plover/plover.cfg
    else
        rm ~/.config/plover/plover.cfg
    fi

vm:
    #!/usr/bin/env -S bash
    nixos-rebuild build-vm --flake .#"$(whoami)"
    just run-vm

run-vm:
    #!/usr/bin/env -S bash
    ./result/bin/run-"$(whoami)"-vm

gcroots:
    ls /nix/var/nix/gcroots/auto/

remove-gcroots:
    sudo rm /nix/var/nix/gcroots/auto/*
