;;; forge-guard.el --- Keep Forge edits from overwriting upstream changes -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (forge "0.4"))
;; Keywords: vc, tools
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; Forge sends an edited issue, pull request or comment as is, so it overwrites any change made upstream since the last
;; pull, such as one made in the browser (magit/forge#146: GitHub can't refuse a stale write).
;;
;; With `forge-guard-mode', submitting an edit on GitHub first fetches the post again.  If its title or body differs
;; from what the edit started from, the upstream change shows as a diff, and Forge asks before overwriting it: only y
;; does, any other key declines and keeps the draft, to merge the change into and submit again.  A change made between
;; that fetch and the write is still lost, and so is one pulled before resuming a draft.

;;; Code:

(require 'forge)
(require 'forge-post)
(require 'diff)

(defvar-local forge-guard--edit-base nil
  "Title and body of the post being edited, as they were when the edit began.")

(defun forge-guard--post-text (title body)
  (cons (and title (string-trim title))
        (string-trim (forge--sanitize-string body))))

(defun forge-guard--post-text-string (text)
  (concat (and (car text) (concat "# " (car text) "\n\n")) (cdr text) "\n"))

(defun forge-guard--record-edit-base ()
  (when (eq forge--submit-post-function #'forge--submit-edit-post)
    (let ((post forge--buffer-post-object))
      (setq forge-guard--edit-base
            (forge-guard--post-text (and (forge--childp post 'forge-topic) (oref post title))
                                    (oref post body))))))

(defun forge-guard--upstream-text (post)
  (let ((topic-p (forge--childp post 'forge-topic)))
    (let-alist (forge-rest post "GET" (if topic-p
                                          "/repos/:owner/:repo/issues/:number"
                                        "/repos/:owner/:repo/issues/comments/:number"))
      (forge-guard--post-text (and topic-p .title) .body))))

(defun forge-guard--show-upstream-change (base upstream)
  (let ((old (generate-new-buffer " *forge edit base*"))
        (new (generate-new-buffer " *forge upstream*")))
    (unwind-protect
        (progn
          (with-current-buffer old (insert (forge-guard--post-text-string base)))
          (with-current-buffer new (insert (forge-guard--post-text-string upstream)))
          (display-buffer (diff-no-select old new "-u" t (get-buffer-create "*Forge upstream change*"))))
      (kill-buffer old)
      (kill-buffer new))))

(defun forge-guard--check-upstream (repo post)
  "Before REPO gets the edit of POST, ask whether to overwrite a change made upstream since the edit began."
  (when (and forge-guard--edit-base
             (forge-github-repository-p repo)
             (seq-some (lambda (class) (object-of-class-p post class))
                       '(forge-issue forge-pullreq forge-issue-post forge-pullreq-post)))
    (let ((upstream (forge-guard--upstream-text post)))
      (unless (equal upstream forge-guard--edit-base)
        (forge-guard--show-upstream-change forge-guard--edit-base upstream)
        (unless (memq (read-key "This post changed upstream since the edit began.  Overwrite it? (y/N) ")
                      '(?y ?Y))
          (setq forge-guard--edit-base upstream)
          (user-error "Not sent: merge the upstream change into the draft, then submit again"))))))

;;;###autoload
(define-minor-mode forge-guard-mode
  "Ask before an edit sent from Forge overwrites a change made upstream since the edit began."
  :global t
  :group 'forge
  (if forge-guard-mode
      (progn
        (add-hook 'forge-edit-post-hook #'forge-guard--record-edit-base)
        (advice-add 'forge--submit-edit-post :before #'forge-guard--check-upstream))
    (remove-hook 'forge-edit-post-hook #'forge-guard--record-edit-base)
    (advice-remove 'forge--submit-edit-post #'forge-guard--check-upstream)))

(provide 'forge-guard)

;;; forge-guard.el ends here
