;; -*- lexical-binding: t -*-

;; This file is loaded before the package system and GUI is initialized
;; <https://www.gnu.org/software/emacs/manual/html_node/emacs/Early-Init-File.html>

;; perf: `setq' rather than `setopt' throughout: `setopt' here adds ~10ms to startup

(setq package-enable-at-startup nil)

;; Delete a stale init.elc: `load' would prefer it over a newer tangled init.el.
(let ((elc (expand-file-name "init.elc" user-emacs-directory)))
  (when (and (file-exists-p elc)
             (file-newer-than-file-p (expand-file-name "init.el" user-emacs-directory) elc))
    (delete-file elc)))

;; Load bytecode instead of native code until startup ends: on macOS, dlopen of
;; an .eln costs far more than reading its .elc, so this halves startup.
;; Libraries loaded before the first frame (evil, ...) stay bytecode for the session.
(setq load-no-native t)
(add-hook 'emacs-startup-hook (lambda () (setq load-no-native nil)))

;; ;; Hide byte compile cache
;; ;; https://github.com/emacscollective/no-littering
;; (when (fboundp 'startup-redirect-eln-cache)
;;   (startup-redirect-eln-cache
;;    (convert-standard-filename
;;     (expand-file-name  "var/eln-cache/" user-emacs-directory))))

(progn ;; Hide some builtin UI
  ;; Frame parameters rather than the modes: frames are created without the bars instead of
  ;; built with them and then redrawn
  (push '(menu-bar-lines . 0) default-frame-alist)
  (push '(tool-bar-lines . 0) default-frame-alist)
  (push '(vertical-scroll-bars) default-frame-alist)
  ;; Hide the initial tty frame's menu bar now: it gets `default-frame-alist' only after
  ;; command-line options run, so a redisplay from `-f magit' would draw the bar
  (unless initial-window-system
    (set-frame-parameter nil 'menu-bar-lines 0))
  (setq menu-bar-mode nil
        tool-bar-mode nil
        scroll-bar-mode nil)
  ;; Keep the frame size when fonts or bars change
  (setq frame-inhibit-implied-resize t)
  (blink-cursor-mode -1)

  (setq inhibit-startup-screen t
        ring-bell-function #'ignore)

  ;; TUI (?)
  (setq visible-cursor nil))

(progn ;; Setup GC
  ;; https://github.com/hlissner/doom-emacs/blob/develop/docs/faq.org

  ;; https://emacs-lsp.github.io/lsp-mode/page/performance
  (setq read-process-output-max (* 1024 1024)) ; 1MB
  (setq toy/gc 100000000) ; 100MB

  ;; maxmize GC on startup
  (setq gc-cons-threshold most-positive-fixnum
        gc-cons-percentage 0.6)

  ;; and then reset it to the preferred value (`toy/gc`)
  (add-hook 'emacs-startup-hook
            (lambda () (setq gc-cons-threshold toy/gc
                             gc-cons-percentage 0.1)))

  ;; Run GC every 60 seconds if emacs is idle.
  (run-with-idle-timer 60.0 t #'garbage-collect)

  ;; Prevent GC from happing in minibuffer
  (defun toy/gc-minibuf () (setq gc-cons-threshold most-positive-fixnum))
  (add-hook 'minibuffer-setup-hook #'toy/gc-minibuf)

  ;; Restore the preferred value after 1 second
  (defun toy/gc-restore () (run-at-time 1 nil (lambda () (setq gc-cons-threshold toy/gc))))
  (add-hook 'minibuffer-exit-hook #'toy/gc-restore))

(progn ;; Long lines
  (setq-default bidi-paragraph-direction 'left-to-right)
  (setq bidi-inhibit-bpa t))

;; Use `plists' for LSP deserialization. This is for `emasc-lsp-booster'.
;; - https://emacs-lsp.github.io/lsp-mode/page/performance/#use-plists-for-deserialization
;; - https://github.com/blahgeek/emacs-lsp-booster
;; See also: `lsp-use-lists' and `emacs-booster' in `flake.nix'.
(defvar toy/use-plists nil)
(when toy/use-plists
  (setenv "LSP_USE_PLISTS" "true"))


;; The checks and benchmarks of `test/' instrument startup through this
(when-let* ((probe (getenv "TOY_EMACS_PROBE")))
  (load probe nil t))
