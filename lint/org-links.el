;;; org-links.el --- Report broken org links with org-lint  -*- lexical-binding: t -*-

;; emacs --batch -Q -l lint/org-links.el FILE...

(require 'org-lint)

(defconst org-links-checkers
  '(link-to-local-file invalid-fuzzy-link invalid-custom-id-link invalid-coderef-link))

(let ((ok t))
  (dolist (file command-line-args-left)
    (with-temp-buffer
      (insert-file-contents file)
      ;; Relative file links resolve against the file's directory
      (setq default-directory (file-name-directory (expand-file-name file)))
      (org-mode)
      (pcase-dolist (`(,_ [,line ,_ ,msg ,_]) (org-lint org-links-checkers))
        (setq ok nil)
        (princ (format "%s:%s: %s\n" file line msg)))))
  (setq command-line-args-left nil)
  (kill-emacs (if ok 0 1)))
