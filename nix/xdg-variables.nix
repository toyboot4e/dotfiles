# Plain attrset, not a module: NixOS sets it in `sessionVariables`, which nix-darwin lacks
{
  XDG_CACHE_HOME = "\${HOME}/.cache";
  XDG_CONFIG_HOME = "\${HOME}/.config";
  XDG_BIN_HOME = "\${HOME}/.local/bin";
  XDG_DATA_HOME = "\${HOME}/.local/share";
  XDG_MUSIC_DIR = "/d/music/bandcamp";
}
