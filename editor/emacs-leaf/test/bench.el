;; -*- lexical-binding: t -*-

;; Writes the init time, as the startup message reports it.

(add-hook 'emacs-startup-hook
          (lambda ()
            (write-region (format "%.3f\n" (float-time (time-subtract after-init-time
                                                                      before-init-time)))
                          nil (getenv "TOY_EMACS_PROBE_OUT") nil 'silent)
            (run-at-time 0.5 nil #'kill-emacs)))
