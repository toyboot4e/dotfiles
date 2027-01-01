{ home, sources }:
{
  pkgs,
  inputs,
  ...
}:
let
  plover-flake = inputs.plover-flake;
  # TODO: Include Python dictionary data
  # harri-numbers = import ./harri-numbers.nix {
  #   inherit plover-flake pkgs sources;
  #   plover-flake-nixpkgs = inputs.plover-flake-nixpkgs;
  # };
  plover-dir =
    if pkgs.stdenvNoCC.hostPlatform.isLinux then
      ".config/plover"
    else
      "Library/Application Support/plover";
in
{
  # rm "$HOME/.config/plover/plover.cfg"
  # rm "$HOME/.config/Open Steno Project/Plover.conf"
  home.file."${plover-dir}/user.json" = {
    text = "{}";
    force = true;
  };
  # Plover replaces the link with a plain file on save, which a stale .hm-backup then blocks
  home.file."${plover-dir}/plover.cfg".force = true;

  imports = [
    plover-flake.homeManagerModules.plover
  ];

  programs.plover = {
    enable = true;
    # package = plover-flake.packages.${pkgs.stdenv.hostPlatform.system}.plover-full;
    package = plover-flake.packages.${pkgs.stdenv.hostPlatform.system}.plover-full.overrideAttrs (
      old: { }
    );

    # plover.cfg
    settings = {
      "Machine Configuration" = {
        machine_type = "Gemini PR";
        auto_start = true;
      };

      "Plugins" = {
        enabled_extensions = [
          "plover_lapwing_aio"
          "plover_auto_reconnect_machine"
          "plover_console_ui"
        ];
      };

      "System" = {
        name = "Lapwing";
      };

      # "System: Lapwing" = {
      #   dictionaries = [
      #     {
      #       enabled = true;
      #       path = "Harri_numbers.py";
      #     }
      #   ];
      # };

      # "Output Configuration".undo_levels = 100;
    };

  };
}
