;; -*- lexical-binding: t -*-

;; Behavior after startup, per $TOY_SMOKE_CASE: noarg, file, eg or egl.

(load (expand-file-name "probe-common" (file-name-directory load-file-name)) nil t)

(defvar toy-probe--tab-line-at-setup nil)

(add-hook 'window-setup-hook
          (lambda () (setq toy-probe--tab-line-at-setup (window-tab-line-height)))
          100)

(defvar toy-probe--evil-at-file-draw 'undrawn)
(defvar toy-probe--margins-at-file-draw nil)

(defun toy-probe--note-file-draw (&rest _)
  (when (buffer-file-name (window-buffer (selected-window)))
    (setq toy-probe--evil-at-file-draw (featurep 'evil)
          toy-probe--margins-at-file-draw (window-margins))
    (remove-hook 'pre-redisplay-functions #'toy-probe--note-file-draw)))
(add-hook 'pre-redisplay-functions #'toy-probe--note-file-draw)

(defun toy-probe-smoke-check (name ok &optional detail)
  (toy-probe-check (format "%s: %s" (getenv "TOY_SMOKE_CASE") name) ok detail))

(defun toy-probe-smoke ()
  (let ((tab-line (window-tab-line-height)))
    (toy-probe-smoke-check "evil is in normal state" (eq (bound-and-true-p evil-state) 'normal)
                           (bound-and-true-p evil-state))
    (toy-probe-smoke-check "tab line keeps its height after startup"
                           (eql tab-line toy-probe--tab-line-at-setup)
                           (format "%S at setup, %S later" toy-probe--tab-line-at-setup tab-line))
    (pcase (getenv "TOY_SMOKE_CASE")
      ("noarg"
       (toy-probe-smoke-check "opens dired" (eq major-mode 'dired-mode) major-mode)
       (toy-probe-smoke-check "reserves the tab line" (eql tab-line 1) tab-line)
       (toy-probe-smoke-check "x is the blackhole delete"
                              (eq (keymap-lookup evil-normal-state-map "x") 'toy/null-x)
                              (keymap-lookup evil-normal-state-map "x")))
      ("file"
       (toy-probe-smoke-check "visits the file" (eq major-mode 'text-mode) major-mode)
       (toy-probe-smoke-check "draws the file before loading evil"
                              (null toy-probe--evil-at-file-draw)
                              (if (eq toy-probe--evil-at-file-draw 'undrawn) "never drawn" "evil loaded"))
       (toy-probe-smoke-check "keeps its margins after the first frame"
                              (equal (window-margins) toy-probe--margins-at-file-draw)
                              (format "%S at first frame, %S later"
                                      toy-probe--margins-at-file-draw (window-margins)))
       (toy-probe-smoke-check "reserves the tab line" (eql tab-line 1) tab-line))
      ("eg"
       (toy-probe-smoke-check "opens magit status" (eq major-mode 'magit-status-mode) major-mode)
       (toy-probe-smoke-check "has no tab line" (eql tab-line 0) tab-line)
       (toy-probe-smoke-check "x discards" (eq (key-binding "x") 'magit-discard) (key-binding "x")))
      ("egl"
       (toy-probe-smoke-check "opens the magit log" (eq major-mode 'magit-log-mode) major-mode)
       (toy-probe-smoke-check "has no tab line" (eql tab-line 0) tab-line)
       (magit-mode-bury-buffer)
       (toy-probe-smoke-check "q returns to magit status"
                              (eq major-mode 'magit-status-mode) major-mode))
      (case (toy-probe-smoke-check "known case" nil case))))
  (toy-probe-finish))

(add-hook 'emacs-startup-hook (lambda () (run-at-time 3 nil #'toy-probe-smoke)))
