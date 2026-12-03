# Just a task runner
# <https://github.com/casey/just>

# shows this help message
help:
    @just -l

[private]
alias h := help

# formats the nix files
format:
    nix fmt flake.nix ssh-keys.nix _sources nix

[private]
alias fmt := format

# updates channels and flakes
update:
    sudo nix-channel --update
    nix flake update

[private]
alias u := update

# updates specific flake input
update-input name:
    nix flake update {{name}}

[private]
alias ui := update-input

# tangles the Emacs init.org into init.el
tangle:
    emacs --batch -Q -l ob-tangle --eval '(org-babel-tangle-file "editor/emacs-leaf/init.org")'

[private]
alias t := tangle

fetch:
    nix run github:berberman/nvfetcher

[private]
alias f := fetch

switch:
    #!/usr/bin/env -S bash -euE
    host="$(whoami)"
    if [ $(uname) = Darwin ] ; then
        sudo nix run nix-darwin --extra-experimental-features 'flakes nix-command' -- switch --flake .#$host --option sandbox false
        just hex
    else
        sudo nixos-rebuild --flake .#$host switch
    fi

[private]
alias s := switch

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

# links home-manager files and, on macOS, applies Hex settings and vocabulary
sync:
    #!/usr/bin/env -S bash -euE
    just link
    if [ $(uname) = Darwin ] ; then
        just hex
    fi

[private]
alias sy := sync

# applies tool/hex settings and vocabulary to Hex
[macos]
hex: hex-settings hex-vocabulary

# applies tool/hex/settings.json to Hex; settings it doesn't name keep their values
[macos]
hex-settings:
    hex settings apply tool/hex/settings.json

# adds tool/hex/vocabulary.txt terms to Hex's vocabulary
[macos]
hex-vocabulary:
    #!/usr/bin/env -S bash -euE
    grep -vE '^\s*(#|$)' tool/hex/vocabulary.txt | while IFS= read -r line ; do
        term="$(sed -E 's/^\s*([^:]*[^: ])\s*:.*/\1/' <<< "$line")"
        spellings="$(sed -E 's/^[^:]*:\s*//; s/\s*,\s*/,/g; s/\s+$//' <<< "$line")"
        hex vocabulary add "$term" --sounds-like "$spellings"
    done

[private]
alias hv := hex-vocabulary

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
