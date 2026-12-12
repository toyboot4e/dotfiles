;; -*- lexical-binding: t -*-

;; Evaluates the forms `check.ts' asks for at moments of startup, and writes their printed
;; values. Spec: $TOY_EMACS_PROBE_SPEC, a JSON object
;;   {"evals": [{"id": ID, "at": MOMENT, "form": FORM}], "instrument": [NAME]}
;; Output: $TOY_EMACS_PROBE_OUT, a JSON object mapping each ID to {"value": PRINTED}
;; or {"error": MESSAGE}. An ID whose moment never comes is left out.
;;
;; Moments: init (end of `after-init-hook'), setup (end of `window-setup-hook'),
;; first-file-draw (the first redisplay of a window showing a file) and settled (3s after
;; startup). Instruments: processes, which records every process spawned into
;; `toy-probe-processes'.

(defvar toy-probe-processes nil)

(defconst toy-probe--spec
  (with-temp-buffer
    (insert-file-contents (getenv "TOY_EMACS_PROBE_SPEC"))
    (json-parse-buffer :object-type 'alist :array-type 'list)))

(defconst toy-probe--evals (alist-get 'evals toy-probe--spec))
(defvar toy-probe--pending (delete-dups (mapcar (lambda (e) (alist-get 'at e)) toy-probe--evals)))
(defconst toy-probe--results (make-hash-table :test 'equal))

(defun toy-probe--finish ()
  (let ((coding-system-for-write 'utf-8))
    (write-region (json-serialize toy-probe--results) nil (getenv "TOY_EMACS_PROBE_OUT") nil 'silent))
  (kill-emacs))

(defun toy-probe--reach (moment)
  (when (member moment toy-probe--pending)
    (dolist (e toy-probe--evals)
      (when (equal (alist-get 'at e) moment)
        (puthash (alist-get 'id e)
                 (condition-case err
                     `((value . ,(prin1-to-string (eval (read (alist-get 'form e)) t))))
                   (error `((error . ,(error-message-string err)))))
                 toy-probe--results)))
    (setq toy-probe--pending (delete moment toy-probe--pending))
    (unless toy-probe--pending
      ;; Not from inside the hook that reached the last moment
      (run-at-time 0 nil #'toy-probe--finish))))

(when (member "processes" (alist-get 'instrument toy-probe--spec))
  (dolist (fn '(make-process call-process call-process-region process-file))
    (advice-add fn :before
                (lambda (&rest args)
                  (push (format "%s %S" fn (seq-take args 3)) toy-probe-processes)))))

(add-hook 'after-init-hook (lambda () (toy-probe--reach "init")) 100)
(add-hook 'window-setup-hook (lambda () (toy-probe--reach "setup")) 100)

(defun toy-probe--note-file-draw (&rest _)
  (when (buffer-file-name (window-buffer (selected-window)))
    (remove-hook 'pre-redisplay-functions #'toy-probe--note-file-draw)
    (toy-probe--reach "first-file-draw")))
(when (member "first-file-draw" toy-probe--pending)
  (add-hook 'pre-redisplay-functions #'toy-probe--note-file-draw))

(add-hook 'emacs-startup-hook
          (lambda ()
            (run-at-time 3 nil #'toy-probe--reach "settled")
            ;; A moment that never comes, such as a file that is never drawn, fails its checks
            (run-at-time 5 nil #'toy-probe--finish)))
