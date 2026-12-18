After editing `init.org`, tangle and byte-compile it, and fix every compiler warning (they are errors):

```sh
emacs --batch --eval "(require 'org)" --eval '(org-babel-tangle-file "init.org")'
emacs --batch --init-directory . -l early-init.el -l byte-compile-env.el -f batch-byte-compile init.el
```
