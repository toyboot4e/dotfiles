After editing `init.org` or a package under `packages/`, tangle and byte-compile them, and fix every compiler warning (they are errors):

```sh
emacs --batch --eval "(require 'org)" --eval '(org-babel-tangle-file "init.org")'
emacs --batch --init-directory . -l early-init.el -l byte-compile-env.el -f batch-byte-compile init.el packages/*/*.el
```

Each directory under `packages/` is a package of its own, with its package headers and autoload cookies, configured from `init.org` with `(leaf NAME :ensure nil ...)`. Nix builds it too: add it to `nix/home-manager/programs/emacs/epkgs.nix`.
