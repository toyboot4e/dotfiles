;;; magit-revision-prefetch.el --- Check the prefetch of the magit patch -*- lexical-binding: t -*-

;; emacs --batch -l magit-revision-prefetch.el
;;
;; Opens commits of a scratch repository and fails when a Magit update changed the queries of
;; a revision buffer: a prefetched answer that no query asks for any more, a query of a commit
;; without refs that the prefetch doesn't answer, or an answer that differs from git's.

(require 'magit)

;; As init.org has them, which leaves their queries to git
(setopt magit-revision-insert-related-refs-display-alist
        '((follows . nil) (precedes . nil) (merged . nil) (contained . nil)))
(remove-hook 'magit-revision-sections-hook #'magit-insert-revision-notes)
(remove-hook 'magit-revision-mode-hook #'bug-reference-mode)

(defvar toy/test-failures 0)

(defun toy/test-fail (format &rest args)
  (setq toy/test-failures (1+ toy/test-failures))
  (message "FAIL %s" (apply #'format format args)))

(defun toy/test-git (&rest args)
  (with-temp-buffer
    (unless (zerop (apply #'call-process "git" nil t nil args))
      (error "git %s: %s" (string-join args " ") (buffer-string)))
    (string-trim (buffer-string))))

(defun toy/test-make-repository ()
  "Make a repository with a root, a merge and refs on its last commit only."
  (setq default-directory (file-name-as-directory (make-temp-file "magit-prefetch" t)))
  (setenv "GIT_CONFIG_GLOBAL" "/dev/null")
  (setenv "GIT_CONFIG_NOSYSTEM" "1")
  (dolist (var '("GIT_AUTHOR_NAME" "GIT_COMMITTER_NAME" "GIT_AUTHOR_EMAIL" "GIT_COMMITTER_EMAIL"))
    (setenv var "test"))
  (cl-flet ((commit (file message)
              (with-temp-file file (insert message))
              (toy/test-git "add" file)
              (toy/test-git "commit" "-q" "-m" message)))
    (toy/test-git "init" "-q" "-b" "main")
    (commit "a" "Root")
    (toy/test-git "checkout" "-q" "-b" "side")
    (commit "b" "Side change\n\nWith a body.")
    (toy/test-git "checkout" "-q" "main")
    (commit "a" "Main change")
    (toy/test-git "merge" "-q" "--no-edit" "side")
    (toy/test-git "branch" "-q" "-D" "side")
    (commit "c" "Last")
    (toy/test-git "tag" "-a" "v1" "-m" "Tag")
    (toy/test-git "tag" "light")))

(defun toy/test-show (rev strict)
  "Open REV and check the queries; with STRICT, every query but the diff is prefetched."
  (maphash (pcase-lambda (`(,dir . ,args) `(,_ ,out ,_))
             (let ((real (let ((magit--git-prefetch nil)
                               (default-directory dir))
                           (with-temp-buffer (magit-process-git t args) (buffer-string)))))
               (unless (equal real out)
                 (toy/test-fail "%s: %S\n  git:      %S\n  prefetch: %S" rev args real out))))
           (magit--revision-prefetch rev))
  (let (asked misses prefetched)
    (cl-letf* ((process-git (symbol-function 'magit-process-git))
               ((symbol-function 'magit-process-git)
                (lambda (destination &rest args)
                  (let ((args (flatten-tree args)))
                    (setq prefetched magit--git-prefetch)
                    (cond ((and magit--git-prefetch
                                (gethash (cons default-directory args) magit--git-prefetch))
                           (push args asked))
                          ((not (or (equal (car args) "show")
                                    (equal (take 2 args) '("log" "--no-walk=unsorted"))
                                    (member args '(("rev-parse" "--show-toplevel")
                                                   ("rev-parse" "--show-cdup")))))
                           (push args misses))))
                  (apply process-git destination args))))
      (magit-show-commit rev))
    (unless prefetched
      (toy/test-fail "%s: nothing prefetched" rev))
    (when prefetched
      (maphash (pcase-lambda (`(,_ . ,args) _)
                 (unless (member args asked)
                   (toy/test-fail "%s: prefetched, but no query asks: git %s"
                                  rev (string-join args " "))))
               prefetched))
    (when strict
      (dolist (args (nreverse misses))
        (toy/test-fail "%s: not prefetched: git %s" rev (string-join args " "))))
    (kill-buffer (magit-get-mode-buffer 'magit-revision-mode))))

(toy/test-make-repository)
(let ((plain (list (toy/test-git "rev-parse" "--short" "HEAD~1")         ; The merge
                   (toy/test-git "rev-parse" "--short" "HEAD~1^2")       ; A branch commit with a body
                   (toy/test-git "rev-list" "--max-parents=0" "HEAD")))  ; The root, by its full oid
      (refs '("HEAD" "main" "v1" "light")))
  (dolist (rev plain) (toy/test-show rev t))
  (dolist (rev refs) (toy/test-show rev nil))
  (delete-directory default-directory t)
  (when (> toy/test-failures 0)
    (kill-emacs 1))
  (message "magit-revision-prefetch: %d revisions pass" (+ (length plain) (length refs))))
