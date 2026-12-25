;;; ep.el --- Daemon side of bin/em  -*- lexical-binding: t -*-

;; bin/em starts each daemon on the socket ep-starting-ID with this file loaded. Once the deferred
;; setup and the preloads are done, the daemon renames its socket to ep-pool-ID, and bin/em claims
;; it by renaming the socket again. A claimed daemon serves one terminal session, which it takes
;; over from the first frame that bin/em's emacsclient makes, and then exits.

(defun ep--join-pool ()
  (let* ((socket (expand-file-name server-name server-socket-dir))
         (dir (file-name-directory socket))
         (id (string-remove-prefix "ep-starting-" (file-name-nondirectory socket))))
    ;; `em stop' and `em refresh' remove the stamp of a daemon they can't reach yet
    (if (file-exists-p (expand-file-name (format "ep-%s.stamp" id) dir))
        (let ((pool (expand-file-name (concat "ep-pool-" id) dir)))
          ;; Collect the preloads' garbage while nobody waits: a GC that comes due on the
          ;; first client frame delays its draw by ~0.4s
          (garbage-collect)
          (rename-file socket pool)
          ;; with-editor points git's emacsclient at `server-name'
          (setq server-name pool)
          ;; Last, after spacious-padding's, which takes colors from the initial frame
          (add-hook 'after-make-frame-functions #'ep--adopt 90))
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

(defun ep--adopt (frame)
  "Take over the session of the bin/em whose emacsclient made FRAME, with its environment.
It runs before the client's files are visited."
  (when-let* ((env (frame-parameter frame 'environment)))
    (remove-hook 'after-make-frame-functions #'ep--adopt)
    ;; bin/em claimed the socket by renaming it
    (setq server-name (replace-regexp-in-string "/ep-pool-\\([^/]*\\)\\'" "/ep-used-\\1" server-name))
    ;; server.el binds `process-environment' while it makes the frame
    (set-default-toplevel-value 'process-environment (copy-sequence env))
    (setopt exec-path (append (parse-colon-path (getenv-internal "PATH" env)) (list exec-directory)))
    (when-let* ((pwd (getenv-internal "PWD" env)))
      (dolist (name '("*scratch*" "*Messages*"))
        (when-let* ((buffer (get-buffer name)))
          (with-current-buffer buffer
            (setq default-directory (file-name-as-directory pwd))))))
    (ep--reload-history)
    (setopt server-client-instructions nil)
    ;; Quitting ends the daemon, after offering to save every buffer, as quitting a plain Emacs does
    (keymap-global-set "<remap> <save-buffers-kill-terminal>" #'save-buffers-kill-emacs)
    (add-hook 'delete-terminal-functions #'ep--terminal-deleted)
    ;; `my-fix-default-bg' makes the background transparent for one frame only
    (when (memq 'my-fix-default-bg (bound-and-true-p after-load-theme-hook))
      (add-hook 'server-after-make-frame-hook #'my-fix-default-bg))
    ;; Before the first redisplay of FRAME: `server-after-make-frame-hook' comes after the
    ;; client's files are visited, and not at all from the minibuffer
    (with-selected-frame frame
      (ep--copy-frame-colors))))

(defun ep--copy-frame-colors ()
  "Copy face colors again, from the client frame.
At load time they were copied from the daemon's initial frame, which has no terminal and so no
colors: faces there take the fallback of their specs."
  (when (bound-and-true-p spacious-padding-mode)
    (spacious-padding-set-faces))
  (when (fboundp 'centaur-tabs-headline-match)
    (centaur-tabs-headline-match)
    (toy/centaur-tabs-underline)))

(defun ep--create-tty-frame (create &rest args)
  "Call CREATE with ARGS without redisplay.
A new tty frame has the faces of the initial frame (black line numbers, a dark tab line) until
`ep--adopt' recolors it, last in `after-make-frame-functions'. The terminal setup and
kitty-graphics before it query the terminal and redisplay while they wait for the answer, which
under load takes long enough to show those faces."
  ;; perf: gcmh leaves an idle daemon at its low threshold (800 KB) until the first key command, and the whole start of
  ;; a session comes before that. GC took half of it
  (when (bound-and-true-p gcmh-mode)
    (gcmh-set-high-threshold))
  (let ((inhibit-redisplay t))
    (apply create args)))

(advice-add 'server-create-tty-frame :around #'ep--create-tty-frame)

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
