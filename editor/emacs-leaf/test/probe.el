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

(defun toy-probe--builtin-p (file)
  (string-prefix-p (file-name-as-directory (file-truename lisp-directory))
                   (file-name-as-directory (file-truename file))))

(defun toy-probe-init-file ()
  "The file name of the init file that startup loaded."
  (file-name-nondirectory
   (car (seq-find (lambda (entry) (string-match-p "/init\\.elc?\\'" (or (car entry) "")))
                  load-history))))

(defun toy-probe-loaded-p (file)
  "Whether FILE, without its extension, was loaded."
  (and (seq-find (lambda (entry)
                   (equal (file-name-sans-extension (or (car entry) "")) (expand-file-name file)))
                 load-history)
       t))

(defun toy-probe-load-path-front ()
  "The package folders on `load-path' ahead of the first builtin one."
  (let (front)
    (catch 'done
      (dolist (dir load-path)
        (if (toy-probe--builtin-p dir)
            (throw 'done nil)
          (push (file-name-nondirectory (directory-file-name dir)) front))))
    (nreverse front)))

(defun toy-probe-builtin-shadows ()
  "The libraries that a package ships although Emacs has them built in."
  (require 'shadow)
  (let ((pairs (load-path-shadows-find)) names)
    (while pairs
      (let ((a (pop pairs)) (b (pop pairs)))
        (unless (eq (toy-probe--builtin-p a) (toy-probe--builtin-p b))
          (push (file-name-nondirectory a) names))))
    (sort (delete-dups names))))

(defun toy-probe-ts-replaced-modes ()
  "The package major modes that a builtin tree-sitter mode replaces."
  (let (modes)
    (dolist (remap treesit-major-mode-remap-alist)
      (let* ((mode (car remap))
             (fn (symbol-function mode))
             (file (cond ((autoloadp fn) (locate-library (cadr fn)))
                         (fn (symbol-file mode 'defun)))))
        (when (and file (not (toy-probe--builtin-p file)))
          (push mode modes))))
    (sort (delete-dups modes))))

;; `toy/lsp-mode-clients' is kept by hand, against what lsp-mode registers
(defun toy-probe-lsp-unlisted-modes ()
  "The modes whose hook starts LSP but that `toy/lsp-mode-clients' leaves out."
  (let (modes)
    (mapatoms
     (lambda (hook)
       (let ((name (symbol-name hook)))
         (when (and (string-suffix-p "-mode-hook" name) (boundp hook)
                    (memq 'toy/lsp-deferred (ensure-list (default-value hook))))
           (let ((mode (intern (string-remove-suffix "-hook" name))))
             (unless (seq-find (lambda (entry) (provided-mode-derived-p mode (car entry)))
                               toy/lsp-mode-clients)
               (push mode modes)))))))
    (sort modes)))

(defun toy-probe-lsp-missing-clients ()
  "Each mode of `toy/lsp-mode-clients' with the client libraries it leaves out that serve it."
  (require 'lsp-mode)
  (let ((owners (make-hash-table)) missing)
    (cl-letf* ((register (symbol-function 'lsp-register-client))
               ((symbol-function 'lsp-register-client)
                (lambda (client)
                  (when load-file-name
                    (puthash (lsp--client-server-id client) (intern (file-name-base load-file-name)) owners))
                  (funcall register client))))
      (dolist (library lsp-client-packages)
        (let ((inhibit-message t)) (ignore-errors (load (symbol-name library) t t)))))
    (dolist (entry toy/lsp-mode-clients)
      (with-temp-buffer
        (setq major-mode (car entry) buffer-file-name "/tmp/x")
        (let (serving)
          (maphash (lambda (id client)
                     (let ((owner (gethash id owners)))
                       (when (and owner (memq owner lsp-client-packages)
                                  (not (memq owner (cdr entry)))
                                  (ignore-errors (lsp--supports-buffer? client)))
                         (cl-pushnew owner serving))))
                   lsp-clients)
          (when serving (push (cons (car entry) (sort serving)) missing)))
        (setq buffer-file-name nil)))
    (nreverse missing)))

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
