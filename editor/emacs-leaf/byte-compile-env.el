;; -*- lexical-binding: t -*-

;; Loaded before byte-compiling init.el. Without it, the compiler doesn't know the
;; functions and variables of lazily loaded packages, nor those defined inside `leaf'
;; blocks, which aren't at top level.

(setq byte-compile-docstring-max-column 120)
(setq byte-compile-error-on-warn t)

(load (expand-file-name "init.el" user-emacs-directory) nil t)

(with-temp-buffer
  (insert-file-contents (expand-file-name "init.el" user-emacs-directory))
  (while (re-search-forward "^ *(leaf \\([^ )\n]+\\)" nil t)
    (with-demoted-errors "byte-compile-env: %S"
      (require (intern (match-string 1)) nil t))))

(dolist (feature '(git-rebase ob-shell skk-tut))
  (require feature nil t))
