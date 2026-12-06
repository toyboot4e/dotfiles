;; -*- lexical-binding: t -*-

(defvar toy-probe--results nil)

(defun toy-probe-check (name ok &optional detail)
  (push (if ok (format "PASS %s" name) (format "FAIL %s: %s" name detail))
        toy-probe--results))

(defun toy-probe-finish ()
  "Write the results to $TOY_EMACS_PROBE_OUT and quit."
  (write-region (concat (string-join (reverse toy-probe--results) "\n") "\n")
                nil (getenv "TOY_EMACS_PROBE_OUT") nil 'silent)
  (kill-emacs))

(provide 'probe-common)
