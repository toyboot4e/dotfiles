sources:
{ lib, pkgs, ... }:
let
  inherit (import ./package.nix { inherit lib pkgs sources; }) emacs bundle;
in
{
  programs.emacs = {
    enable = true;
    package = emacs;
  };

  xdg.dataFile."emacs/toy-bundle".source = bundle;
}
