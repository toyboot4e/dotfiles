;; -*- lexical-binding: t -*-

;; Init must not load these nor spawn processes: they belong after the first frame or on
;; first use.

(load (expand-file-name "probe-common" (file-name-directory load-file-name)) nil t)

(defconst toy-probe-unloaded
  '(evil evil-core org org-ai magit transient nerd-icons finder-inf centaur-tabs projectile
    doom-modeline vertico marginalia consult corfu embark envrc editorconfig lsp-mode eglot
    flycheck tree-sitter go-mode hydra undo-tree diff-hl dired tempel leaf-keywords))

(defvar toy-probe--processes nil)

(dolist (fn '(make-process call-process call-process-region process-file))
  (advice-add fn :before
              (lambda (&rest args)
                (push (format "%s %S" fn (seq-take args 3)) toy-probe--processes))))

(add-hook 'after-init-hook
          (lambda ()
            (dolist (feature toy-probe-unloaded)
              (toy-probe-check (format "init does not load %s" feature)
                               (not (featurep feature)) "loaded"))
            (toy-probe-check "init spawns no process" (null toy-probe--processes)
                             (string-join (reverse toy-probe--processes) "; "))
            (toy-probe-finish))
          100)
