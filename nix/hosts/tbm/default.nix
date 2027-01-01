# `home-manager` configuraiton
{
  config,
  pkgs,
  inputs,
  ...
}:
let
  sources = pkgs.callPackage ../../../_sources/generated.nix { };
in
{
  imports = [
    ../../home-manager/packages.nix
    ../../home-manager/packages-rich.nix
    ../../home-manager/links.nix
    (import ../../home-manager/programs/fish sources)
    (import ../../home-manager/programs/mpv sources)
    ../../home-manager/programs/tmux
    (import ../../home-manager/programs/plover {
      home = config.home;
      inherit sources;
    })
    ../../home-manager/programs/qlover
    (import ../../home-manager/programs/emacs sources)
    ./desktop.nix
    ./de/x.nix
    ./de/wayland.nix
    ./input-mozc.nix
    ./services.nix
    ./virtual.nix
  ];

  # boot.kernelPackages = pkgs.linuxPackages_latest;

  home.packages = with pkgs; [
    # Runs `bin/em` and `bin/wt`; macOS gets it from Homebrew
    bun

    emacs-lsp-booster

    # ryoppippi/nix-claude-code
    claude-code-fhs
    # `sandbox.failIfUnavailable` in ~/.claude/settings.json needs both
    bubblewrap
    socat

    # appimage-run
    # aider-chat

    obs-studio
    # xdot

    # pwn
    # checksec
    # pwndbg

    # Translation
    # poedit

    # online-judge-tools
    # my-pkgs.online-judge-verify-helper

    # arandr
    # bluetuith
    # nemo
    nautilus
    thunar

    # devbox
    # geekbench
    # meson
    ninja
    exiftool
    zip
    moreutils

    # Emacs
    libvterm

    # CPU temperature
    lm_sensors

    # goenv
    # idris2.. using `idris2-pack` instead
    # https://github.com/stefan-hoeck/idris2-pack
    # chez
    # zig
    # zls
    # swiPrologWithGui

    sway-scratch

    # docker
    readline
    rlwrap
    sqlite-interactive
    sqlite-web
    sqlite-utils
    evince
    # qpdfview
    ghostscript
    pdfarranger

    # https://github.com/mkaz/termgraph
    # python311Packages.termgraph
    # https://github.com/red-data-tools/YouPlot

    blender
    gimp
    # cider

    # kicad-small
    # qmk

    # openai-whisper-cpp
    # (openai-whisper.override { cudaSupport = true; })
    # whisper-ctranslate2

    # purescript
    # ruby

    # TODO: replace `sxhkd` package with `sxhkd` service
    # sxhkd

    # GUI
    # broken in nixos-unstable: npm-lockfile-fix 0.1.1 fails its metadata check, which says 0.1.0
    # drawio
    # vkmark
    # steamtinkerlaunch
    # simplescreenrecorder

    # password manager
    # bitwarden-desktop
    bitwarden-cli
    bitwarden-menu

    # CI
    pinact
    zizmor
  ];

  # This value determines the Home Manager release that your
  # configuration is compatible with. This helps avoid breakage
  # when a new Home Manager release introduces backwards
  # incompatible changes.
  #
  # You can update Home Manager without changing this value. See
  # the Home Manager release notes for a list of state version
  # changes in each release.
  home.stateVersion = "22.11";
}
