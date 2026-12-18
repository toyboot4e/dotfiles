{
  homebrew = {
    # WARNING: It deletes homebrew packages not installed via Nix
    onActivation.cleanup = "uninstall";
    taps = [ "gcenx/wine" ];
    brews = [
      "ghcup"
      "winetricks"
    ];
    casks = [
      "claude"
      "gimp"
      "gcenx/wine/wine@staging"
    ];
  };
}
