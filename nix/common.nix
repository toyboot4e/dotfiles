# Base system shared by NixOS (`nix/nixos`) and macOS (`nix/nix-darwin`)
{
  nixpkgs.config.allowUnfree = true;

  nix = {
    settings = {
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      extra-substituters = [ "https://tj.cachix.org" ];
      extra-trusted-public-keys = [ "tj.cachix.org-1:WOs8N8itsIfFxyuLB2cseHM0UqM0D2HtKDDpVgH0onY=" ];
    };

    # The schedule is set per OS, as the option differs
    gc = {
      automatic = true;
      options = "--delete-older-than 7d";
    };
  };
}
