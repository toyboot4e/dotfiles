After editing `init.org` or a package under `packages/`, tangle and byte-compile them, and fix every compiler warning (they are errors):

```sh
emacs --batch --eval "(require 'org)" --eval '(org-babel-tangle-file "init.org")'
emacs --batch --init-directory . -l early-init.el -l byte-compile-env.el -f batch-byte-compile init.el packages/*.el/[!.]*.el
```

Each directory under `packages/` is a package of its own and a git repository of its own (`github.com/toyboot4e/NAME.el`), which dotfiles ignores: commit and push inside it. `init.org` configures it with `(leaf NAME :ensure nil ...)` and loads the clone ahead of the Nix build. Nix builds it from GitHub through `nvfetcher.toml` and `nix/home-manager/programs/emacs/epkgs.nix`: after a push, refetch only it with `nix run github:berberman/nvfetcher -- -f emacs-NAME`.
