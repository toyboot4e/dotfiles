;;; org-links.el --- Report broken org links with org-lint  -*- lexical-binding: t -*-

;; emacs --batch -Q -l lint/org-links.el FILE...

(require 'org-lint)

(defconst org-links-checkers
  '(link-to-local-file invalid-fuzzy-link invalid-custom-id-link invalid-coderef-link))

;; Such as the clones under editor/emacs-leaf/packages/, which a checkout may lack
(defun org-links-ignored-by-git-p (msg)
  "Whether MSG reports a missing file that git ignores."
  (and (string-match "\\`Link to non-existent local file \"\\(.*\\)\"\\'" msg)
       (eq 0 (call-process "git" nil nil nil "check-ignore" "-q" "--" (match-string 1 msg)))))

(let ((ok t))
  (dolist (file command-line-args-left)
    (with-temp-buffer
      (insert-file-contents file)
      ;; Relative file links resolve against the file's directory
      (setq default-directory (file-name-directory (expand-file-name file)))
      (org-mode)
      (pcase-dolist (`(,_ [,line ,_ ,msg ,_]) (org-lint org-links-checkers))
        (unless (org-links-ignored-by-git-p msg)
          (setq ok nil)
          (princ (format "%s:%s: %s\n" file line msg))))))
  (setq command-line-args-left nil)
  (kill-emacs (if ok 0 1)))
