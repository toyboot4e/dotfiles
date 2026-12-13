# `nix run .#emacs`: init.org's Emacs with its state in one directory instead of ~/.emacs.d
{ lib, pkgs }:
let
  sources = pkgs.callPackage ../../../../_sources/generated.nix { };
  inherit (import ./package.nix { inherit lib pkgs sources; }) emacs bundle;

  root = ../../../../editor/emacs-leaf;
  src = lib.fileset.toSource {
    inherit root;
    fileset = lib.fileset.unions (
      map (f: root + "/${f}") [
        "early-init.el"
        "init.org"
        "byte-compile-env.el"
        "tempel-snippets.el"
        "themes"
      ]
    );
  };

  config = pkgs.runCommand "toy-emacs-config" { nativeBuildInputs = [ emacs ]; } ''
    cp -r ${src} $out
    chmod -R u+w $out
    cd $out
    emacs --batch --eval "(require 'org)" --eval '(org-babel-tangle-file "init.org")'
  '';

  files = [
    "early-init.el"
    "init.el"
    "init.org"
    "byte-compile-env.el"
    "tempel-snippets.el"
    "themes"
  ];
in
pkgs.writeShellApplication {
  name = "toy-emacs";
  runtimeInputs = [ pkgs.emacs-lsp-booster ];
  text = ''
    dir=''${TOY_EMACS_DIR:-''${XDG_STATE_HOME:-$HOME/.local/state}/toy-emacs}
    mkdir -p "$dir"

    # Store files all date from 1970, so early-init.el never finds init.elc stale
    if [ "$(readlink "$dir/init.el" || true)" != ${config}/init.el ]; then
      rm -f "$dir/init.elc"
    fi
    for f in ${lib.escapeShellArgs files}; do
      ln -sfn "${config}/$f" "$dir/$f"
    done

    export TOY_EMACS_BUNDLE=${bundle}
    exec ${lib.getExe emacs} --init-directory "$dir" "$@"
  '';
  meta.description = "Emacs with init.org, keeping its state in $TOY_EMACS_DIR";
}
