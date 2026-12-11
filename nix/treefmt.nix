# `nix fmt`; hk runs it too, so formatters are configured here only
{ pkgs }:
pkgs.nixfmt-tree.override {
  runtimeInputs = with pkgs; [
    fish
    ruff
    stylua
    taplo
  ];
  settings = {
    on-unmatched = "debug";
    formatter = {
      fish_indent = {
        command = "fish_indent";
        options = [ "--write" ];
        includes = [ "*.fish" ];
      };
      ruff-format = {
        command = "ruff";
        options = [
          "format"
          "--quiet"
        ];
        includes = [
          "*.py"
          "tool/tmux/bin/tmux_equalize"
        ];
      };
      stylua = {
        command = "stylua";
        options = [
          "--indent-type"
          "Spaces"
          "--indent-width"
          "2"
        ];
        includes = [ "*.lua" ];
      };
      taplo = {
        command = "taplo";
        options = [ "format" ];
        includes = [ "*.toml" ];
      };
    };
  };
}
