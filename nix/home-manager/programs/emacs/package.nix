# Emacs with the packages init.org declares, shared by home-manager and `nix run .#emacs`
{
  lib,
  pkgs,
  sources,
}:
let
  emacs = if pkgs.stdenv.hostPlatform.isDarwin then pkgs.emacs31 else pkgs.emacs-unstable;

  # Fixes to package internals: unlike advice in init.org, a patch that no longer applies fails the build
  patches = {
    centaur-tabs = [ ./patches/centaur-tabs-icon-inherit-default.patch ];
    envrc = [ ./patches/envrc-wait-on-output.patch ];
    evil = [
      ./patches/evil-insert-one-change-across-c-o.patch
      ./patches/evil-keep-row-on-displayed-text.patch
    ];
    lsp-mode = [ ./patches/lsp-mode-modeline-no-treemacs.patch ];
    magit = [ ./patches/magit-refresh-cache-on-commit.patch ];
    neotree = [ ./patches/neotree-create-node-keep-buffer.patch ];
  };

  # Fail the build when a package update breaks a patch that still applies
  checks = {
    evil = {
      doInstallCheck = true;
      installCheckPhase = ''
        runHook preInstallCheck
        HOME=$TMPDIR emacs --batch -f package-activate-all \
          -L "$(echo $out/share/emacs/site-lisp/elpa/evil-*)" \
          -l ${./tests/evil-c-o-repeat.el}
        HOME=$TMPDIR emacs --batch -f package-activate-all \
          -L "$(echo $out/share/emacs/site-lisp/elpa/evil-*)" \
          -l ${./tests/evil-ensure-column-display.el}
        runHook postInstallCheck
      '';
    };
    magit = {
      doInstallCheck = true;
      nativeInstallCheckInputs = [ pkgs.git ];
      installCheckPhase = ''
        runHook preInstallCheck
        HOME=$TMPDIR emacs --batch -f package-activate-all \
          -L "$(echo $out/share/emacs/site-lisp/elpa/magit-*)" \
          -l ${./tests/magit-revision-prefetch.el}
        runHook postInstallCheck
      '';
    };
  };

  # The packages that init.org declares (minus `:ensure nil` blocks), with their dependencies
  withPackages = pkgs.emacsWithPackagesFromUsePackage {
    config = ../../../../editor/emacs-leaf/init.org;
    # The org parser reads only per-block `:tangle`, not `#+PROPERTY: header-args :tangle yes`
    alwaysTangle = true;
    alwaysEnsure = true;
    defaultInitFile = false;
    package = emacs;
    extraEmacsPackages = import ./epkgs.nix { inherit pkgs sources; };
    override =
      _final: prev:
      lib.mapAttrs (
        name: ps:
        prev.${name}.overrideAttrs (
          old: { patches = (old.patches or [ ]) ++ ps; } // (checks.${name} or { })
        )
      ) patches;
  };

  # The wrapper's subdirs.el would put every package dir on `load-path`: init.org loads this
  # bundle instead, which links most packages into one dir
  bundle = pkgs.runCommand "emacs-package-bundle" { nativeBuildInputs = [ emacs ]; } ''
    emacs --batch -Q -l ${./bundle.el} -f toy-bundle-build ${withPackages.deps} $out
  '';
in
{
  inherit bundle;
  emacs = (pkgs.emacsPackagesFor emacs).emacsWithPackages (epkgs: [
    epkgs.treesit-grammars.with-all-grammars
  ]);
}
