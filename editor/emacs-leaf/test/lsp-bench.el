;;; lsp-bench.el --- Probe of bench-lsp.ts  -*- lexical-binding: t -*-

;; Writes when each step towards a ready server came, in seconds from process start, as a JSON
;; object to $TOY_EMACS_PROBE_OUT, then exits.

(defvar toy-lsp-bench--marks nil)

(defun toy-lsp-bench--mark (step)
  (unless (assq step toy-lsp-bench--marks)
    (push (cons step (float-time (time-subtract nil before-init-time))) toy-lsp-bench--marks)))

(defun toy-lsp-bench--finish ()
  (with-temp-file (getenv "TOY_EMACS_PROBE_OUT")
    (insert (json-encode (reverse toy-lsp-bench--marks))))
  (kill-emacs))

(add-hook 'window-setup-hook (lambda () (toy-lsp-bench--mark 'frame)))
(with-eval-after-load 'lsp-mode
  (toy-lsp-bench--mark 'lsp-mode)
  (advice-add 'lsp--start-workspace :before (lambda (&rest _) (toy-lsp-bench--mark 'server)))
  (add-hook 'lsp-after-initialize-hook
            (lambda ()
              (toy-lsp-bench--mark 'ready)
              (run-at-time 0 nil #'toy-lsp-bench--finish))))
(run-at-time 90 nil #'toy-lsp-bench--finish)

;;; lsp-bench.el ends here
