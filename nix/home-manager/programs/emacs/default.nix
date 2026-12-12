sources:
{ lib, pkgs, ... }:
let
  # Fixes to package internals: unlike advice in init.org, a patch that no longer applies fails the build
  patches = {
    centaur-tabs = [ ./patches/centaur-tabs-icon-inherit-default.patch ];
    embark = [ ./patches/embark-become-find-file-full-path.patch ];
    envrc = [ ./patches/envrc-wait-on-output.patch ];
    magit = [ ./patches/magit-refresh-cache-on-commit.patch ];
    neotree = [
      ./patches/neotree-create-node-keep-buffer.patch
      ./patches/neotree-header-last-folder.patch
    ];
  };
in
{
  programs.emacs = {
    enable = true;
    package = pkgs.emacsWithPackagesFromUsePackage {
      # TODO does it work? (`.el`?)
      config = ../../../../editor/emacs-leaf/init.org;
      # TODO: byte compilation
      # defaultInitFile = true;
      defaultInitFile = false;
      # package = pkgs.emacs-unstable;
      # package = pkgs.emacs-git;
      # package = pkgs.emacs;
      package = if pkgs.stdenv.hostPlatform.isDarwin then pkgs.emacs31 else pkgs.emacs-unstable;
      alwaysEnsure = true; # use nixpkgs
      extraEmacsPackages = import ./epkgs.nix { inherit pkgs sources; };
      override =
        _final: prev:
        lib.mapAttrs (
          name: ps: prev.${name}.overrideAttrs (old: { patches = (old.patches or [ ]) ++ ps; })
        ) patches;
    };
  };
}
