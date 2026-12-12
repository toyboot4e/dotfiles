;;; ep.el --- Daemon side of bin/em  -*- lexical-binding: t -*-

;; bin/em starts each daemon on the socket ep-starting-ID with this file loaded. Once the deferred
;; setup and the preloads are done, the daemon renames its socket to ep-pool-ID, and bin/em claims
;; it by renaming the socket again. A claimed daemon serves one terminal session and then exits.

(defun ep--join-pool ()
  (let* ((socket (expand-file-name server-name server-socket-dir))
         (dir (file-name-directory socket))
         (id (string-remove-prefix "ep-starting-" (file-name-nondirectory socket))))
    ;; `em stop' and `em refresh' remove the stamp of a daemon they can't reach yet
    (if (file-exists-p (expand-file-name (format "ep-%s.stamp" id) dir))
        (let ((pool (expand-file-name (concat "ep-pool-" id) dir)))
          (rename-file socket pool)
          ;; with-editor points git's emacsclient at `server-name'
          (setq server-name pool))
      (delete-file socket)
      (ep-quit))))

(defvar ep-warm-files '("x.hs" "x.rs" "x.nix" "x.ts" "x.tsx" "x.py" "x.go" "x.c" "x.cpp" "x.lua"
                        "x.sh" "x.typ" "x.yaml" "x.json" "x.md" "x.el")
  "File names whose major modes the daemon sets up once while preloading.
The first buffer of a mode pays for loading it and compiling its tree-sitter queries.")

(defun ep--warm (name)
  "Set up the major mode for file NAME in a scratch buffer, without language servers or direnv."
  (with-temp-buffer
    (let ((buffer-file-name (expand-file-name name temporary-file-directory)))
      (cl-letf (((symbol-function 'toy/lsp-deferred) #'ignore)
                ((symbol-function 'lsp-deferred) #'ignore)
                ((symbol-function 'lsp) #'ignore)
                ((symbol-function 'envrc-mode) #'ignore))
        (with-demoted-errors "ep: warming %S" (set-auto-mode))))))

;; What opening a first file, dired or magit would load, and what the first terminal frame does
(toy/defer-require 'nerd-icons 'nerd-icons-dired 'org 'magit 'vc-git 'term/xterm 'term/tmux)
(dolist (name ep-warm-files)
  (toy/deferred-add (lambda () (ep--warm name)) 'queue))
(toy/lsp-load t #'ep--join-pool)

(defun ep-quit ()
  "Quit without running `kill-emacs-hook': an idle daemon has no state worth saving, and its
copies of recentf, savehist and the like are older than the files."
  (setq kill-emacs-hook nil)
  (kill-emacs))

(defun ep--reload-history ()
  "Read again the history files that other sessions may have written since this daemon started."
  (when (bound-and-true-p recentf-mode)
    (recentf-load-list))
  (when (and (bound-and-true-p savehist-mode) (file-exists-p savehist-file))
    (load savehist-file t t t))
  (when (bound-and-true-p save-place-loaded)
    (setq save-place-loaded nil)
    (save-place-load-alist-from-file)))

(defun ep--terminal-deleted (_terminal)
  ;; Like a plain terminal Emacs losing its terminal: auto-save, then exit
  (run-at-time 0 nil (lambda () (do-auto-save t) (kill-emacs))))

(defun ep-adopt (env-file)
  "Take over the session of the bin/em that wrote ENV-FILE, NUL-separated as `env -0' prints it."
  ;; bin/em claimed the socket by renaming it
  (setq server-name (replace-regexp-in-string "/ep-pool-\\([^/]*\\)\\'" "/ep-used-\\1" server-name))
  (let ((env (split-string (with-temp-buffer
                             (insert-file-contents env-file)
                             (buffer-string))
                           "\0" t)))
    (delete-file env-file)
    (setq process-environment env)
    (setopt exec-path (append (parse-colon-path (getenv "PATH")) (list exec-directory))))
  (ep--reload-history)
  (setopt server-client-instructions nil)
  ;; Quitting ends the daemon, after offering to save every buffer, as quitting a plain Emacs does
  (keymap-global-set "<remap> <save-buffers-kill-terminal>" #'save-buffers-kill-emacs)
  (add-hook 'delete-terminal-functions #'ep--terminal-deleted)
  ;; `my-fix-default-bg' makes the background transparent for one frame only
  (when (memq 'my-fix-default-bg (bound-and-true-p after-load-theme-hook))
    (add-hook 'server-after-make-frame-hook #'my-fix-default-bg))
  (add-hook 'server-after-make-frame-hook #'ep--copy-frame-colors)
  t)

(defun ep--copy-frame-colors ()
  "Copy face colors again, from the client frame.
At load time they were copied from the daemon's initial frame, which has no terminal and so no
colors: faces there take the fallback of their specs."
  (when (fboundp 'centaur-tabs-headline-match)
    (centaur-tabs-headline-match)
    (toy/centaur-tabs-underline)))

(defun ep-start ()
  "Open dired on the directory bin/em ran in, as a plain start without arguments does."
  (dired (getenv "PWD"))
  nil)

(defun ep-call (fn)
  "Call the command FN in the directory bin/em ran in, as `emacs -f' does."
  (let ((default-directory (file-name-as-directory (getenv "PWD"))))
    (call-interactively fn))
  nil)

;;; ep.el ends here
