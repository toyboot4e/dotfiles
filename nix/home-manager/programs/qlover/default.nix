{ inputs, ... }:
{
  imports = [ inputs.qlover.homeModules.default ];

  programs.qlover = {
    enable = true;
    plugins = { inherit (inputs) qlover-defaults; };
    # `settings` stays unset: it would make `config.toml` read-only, and the GUI could not save to it
  };
}
