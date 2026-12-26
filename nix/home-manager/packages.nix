# Shared between macOS and NixOS
{ pkgs, ... }:
{
  programs.direnv = {
    enable = true;
    nix-direnv.enable = true;
  };

  home.packages = with pkgs; [
    # --------------------------------------------------------------------------------
    # Terminal
    # --------------------------------------------------------------------------------

    # terminal
    # kitty
    alacritty

    # dev env
    # mise

    # commands
    zoxide
    tealdeer

    # text editors
    neovim

    # Emacs
    enchant
    # emacsPackages.jinx # https://github.com/minad/jinx
    libtool

    git
    delta
    diff-so-fancy
    gh
    ghq

    # build tools
    gnumake
    # hyperfine
    hk
    just
    watchexec

    # --------------------------------------------------------------------------------
    # CLI tools
    # --------------------------------------------------------------------------------

    # fuzzy finders
    fzf

    # utilities
    as-tree
    bat
    eza
    fd
    # broken in nixos-unstable: https://github.com/NixOS/nixpkgs/pull/607165
    # ranger
    rename
    ripgrep
    tokei

    # filters
    jq
    yq-go
    pup

    # general linters
    # codebook
    ruff
    rumdl
    shellcheck

    # encoding
    nkf

    # nix
    nil # Nix LSP: https://github.com/oxalica/nil
    nixfmt
    # nix-search-tv
    nvfetcher
    rippkgs
    # television

    # ascii art
    cmatrix
    figlet

    # --------------------------------------------------------------------------------
    # GUI
    # --------------------------------------------------------------------------------

    # browsers
    # google-chrome
    # chromedriver
    # qutebrowser # not available on macOS

    # text editors
    vscode

    # SNS
    zoom-us

    # drawing
    # inkscape

    # --------------------------------------------------------------------------------
    # Languages
    # --------------------------------------------------------------------------------

    # C
    cmake
    gcc
    # gdb

    # JS
    # deno
    ni

    # OCaml
    # ocaml
    # opam
    # dune_3
    # ocamlPackages.merlin

    # Python
    python3
    ty
    # FIXME: ansible broke build on mp(I forgot where)
    # ansible

    # YAML
    yamlfmt

    # monitoring
    ncdu
    gtop

    # --------------------------------------------------------------------------------
    # Typesetting or SSG
    # --------------------------------------------------------------------------------

    # Tex
    (texliveSmall.withPackages (ps: [
      ps.dvipng
      ps.stix2-type1
      # For dvipng to report the baseline of a LaTeX preview
      ps.preview
    ]))
    minify
    # mdbook

    typst
    tinymist

    # --------------------------------------------------------------------------------
    # Image processing
    # --------------------------------------------------------------------------------

    ffmpeg
    imagemagick
    ghostscript

    # --------------------------------------------------------------------------------
    # Behind the scenes
    # --------------------------------------------------------------------------------

    # documentation
    ditaa
    gnuplot
    graphviz
    jdk
    (callPackage ../pkgs/merman.nix { })
    plantuml
  ];
}
