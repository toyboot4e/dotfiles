;; -*- lexical-binding: t -*-

;; This file is loaded before the package system and GUI is initialized
;; <https://www.gnu.org/software/emacs/manual/html_node/emacs/Early-Init-File.html>

;; perf: `setq' rather than `setopt' throughout: `setopt' here adds ~10ms to startup

(setq package-enable-at-startup nil)

;; Delete a stale init.elc or .elc of a package under packages/: `load' would prefer it over a newer
;; .el.
(dolist (el (cons (expand-file-name "init.el" user-emacs-directory)
                  (file-expand-wildcards (expand-file-name "packages/*.el/[!.]*.el" user-emacs-directory))))
  (let ((elc (concat el "c")))
    (when (and (file-exists-p elc) (file-newer-than-file-p el elc))
      (delete-file elc))))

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

  ;; Turn GC off until the deferred setup ends: init.org's last deferred body hands it to gcmh.
  ;; Batch runs have no command loop to run that body.
  (setq gc-cons-threshold (if noninteractive (* 128 1024 1024) most-positive-fixnum)
        gc-cons-percentage 0.6)
  (add-hook 'emacs-startup-hook (lambda () (setq gc-cons-percentage 0.1))))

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
