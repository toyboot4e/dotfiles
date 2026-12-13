;;; bench-lsp.el --- Probe of bench-lsp.ts  -*- lexical-binding: t -*-

;; Writes when each step towards a ready server came, in seconds from process start, as a JSON
;; object to $TOY_EMACS_PROBE_OUT, then exits.

(defvar toy-bench-lsp--marks nil)

(defun toy-bench-lsp--mark (step)
  (unless (assq step toy-bench-lsp--marks)
    (push (cons step (float-time (time-subtract nil before-init-time))) toy-bench-lsp--marks)))

(defun toy-bench-lsp--finish ()
  (with-temp-file (getenv "TOY_EMACS_PROBE_OUT")
    (insert (json-encode (reverse toy-bench-lsp--marks))))
  (kill-emacs))

(add-hook 'window-setup-hook (lambda () (toy-bench-lsp--mark 'frame)))
(with-eval-after-load 'lsp-mode
  (toy-bench-lsp--mark 'lsp-mode)
  (advice-add 'lsp--start-workspace :before (lambda (&rest _) (toy-bench-lsp--mark 'server)))
  (add-hook 'lsp-after-initialize-hook
            (lambda ()
              (toy-bench-lsp--mark 'ready)
              (run-at-time 0 nil #'toy-bench-lsp--finish))))
(run-at-time 90 nil #'toy-bench-lsp--finish)

;;; bench-lsp.el ends here
