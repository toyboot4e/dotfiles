;; -*- lexical-binding: t -*-

;; Evaluates the forms `moments.ts' asks for at moments of startup, and writes their printed
;; values. Spec: $TOY_EMACS_PROBE_SPEC, a JSON object
;;   {"evals": [{"id": ID, "at": MOMENT, "form": FORM}], "instrument": [NAME], "keep": BOOL}
;; Output: $TOY_EMACS_PROBE_OUT, a JSON object mapping each ID to {"value": PRINTED}
;; or {"error": MESSAGE}. An ID whose moment never comes is left out. Emacs exits once it
;; writes them, unless keep is true.
;;
;; Moments: init (end of `after-init-hook'), setup (end of `window-setup-hook'),
;; first-file-draw (the first redisplay of a window showing a file) and settled (3s after
;; startup). Instruments: processes, which records every process spawned into
;; `toy-moments-processes'.

(defvar toy-moments-processes nil)

(defun toy-moments--builtin-p (file)
  "Whether FILE is under `lisp-directory', or is the bundle's dir of links to it."
  (or (string-prefix-p (file-name-as-directory (file-truename lisp-directory))
                       (file-name-as-directory (file-truename file)))
      (equal (file-name-as-directory (expand-file-name file))
             (file-name-as-directory (or (cdr (bound-and-true-p toy-bundle-builtin)) "")))))

(defun toy-moments-init-file ()
  "The file name of the init file that startup loaded."
  (file-name-nondirectory
   (car (seq-find (lambda (entry) (string-match-p "/init\\.elc?\\'" (or (car entry) "")))
                  load-history))))

(defun toy-moments-loaded-p (file)
  "Whether FILE, without its extension, was loaded."
  (and (seq-find (lambda (entry)
                   (equal (file-name-sans-extension (or (car entry) "")) (expand-file-name file)))
                 load-history)
       t))

(defun toy-moments-load-path-front ()
  "The packages whose folders are on `load-path' ahead of the first builtin one."
  (let (front)
    (catch 'done
      (dolist (dir load-path)
        (if (toy-moments--builtin-p dir)
            (throw 'done nil)
          (push (replace-regexp-in-string "-[0-9.]+\\'" "" (file-name-nondirectory (directory-file-name dir)))
                front))))
    (nreverse front)))

(defun toy-moments-builtin-shadows ()
  "The libraries that a package ships although Emacs has them built in."
  (require 'shadow)
  (let ((pairs (load-path-shadows-find)) names)
    (while pairs
      (let ((a (pop pairs)) (b (pop pairs)))
        (unless (eq (toy-moments--builtin-p a) (toy-moments--builtin-p b))
          (push (file-name-nondirectory a) names))))
    (sort (delete-dups names))))

(defun toy-moments-ts-replaced-modes ()
  "The package major modes that a builtin tree-sitter mode replaces."
  (let (modes)
    (dolist (remap treesit-major-mode-remap-alist)
      (let* ((mode (car remap))
             (fn (symbol-function mode))
             (file (cond ((autoloadp fn) (locate-library (cadr fn)))
                         (fn (symbol-file mode 'defun)))))
        (when (and file (not (toy-moments--builtin-p file)))
          (push mode modes))))
    (sort (delete-dups modes))))

;; `toy/lsp-mode-clients' is kept by hand, against what lsp-mode registers
(defun toy-moments-lsp-unlisted-modes ()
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

(defun toy-moments-lsp-missing-clients ()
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

(defconst toy-moments--spec
  (with-temp-buffer
    (insert-file-contents (getenv "TOY_EMACS_PROBE_SPEC"))
    (json-parse-buffer :object-type 'alist :array-type 'list :false-object nil)))

(defconst toy-moments--evals (alist-get 'evals toy-moments--spec))
(defvar toy-moments--pending (delete-dups (mapcar (lambda (e) (alist-get 'at e)) toy-moments--evals)))
(defconst toy-moments--results (make-hash-table :test 'equal))

(defvar toy-moments--evaluating nil)

(defun toy-moments--give-up ()
  "Finish without the moments that never came, but let a running evaluation end first."
  (if toy-moments--evaluating
      (run-at-time 1 nil #'toy-moments--give-up)
    (toy-moments--finish)))

(defun toy-moments--finish ()
  (let ((coding-system-for-write 'utf-8))
    (write-region (json-serialize toy-moments--results) nil (getenv "TOY_EMACS_PROBE_OUT") nil 'silent))
  (unless (alist-get 'keep toy-moments--spec)
    (kill-emacs)))

(defun toy-moments--reach (moment)
  (when (member moment toy-moments--pending)
    (let ((toy-moments--evaluating t))
      (dolist (e toy-moments--evals)
        (when (equal (alist-get 'at e) moment)
          (puthash (alist-get 'id e)
                   (condition-case err
                       `((value . ,(prin1-to-string (eval (read (alist-get 'form e)) t))))
                     (error `((error . ,(error-message-string err)))))
                   toy-moments--results))))
    (setq toy-moments--pending (delete moment toy-moments--pending))
    (unless toy-moments--pending
      ;; Not from inside the hook that reached the last moment
      (run-at-time 0 nil #'toy-moments--finish))))

(when (member "processes" (alist-get 'instrument toy-moments--spec))
  (dolist (fn '(make-process call-process call-process-region process-file))
    (advice-add fn :before
                (lambda (&rest args)
                  (push (format "%s %S" fn (seq-take args 3)) toy-moments-processes)))))

(add-hook 'after-init-hook (lambda () (toy-moments--reach "init")) 100)
(add-hook 'window-setup-hook (lambda () (toy-moments--reach "setup")) 100)

(defun toy-moments--note-file-draw (&rest _)
  (when (buffer-file-name (window-buffer (selected-window)))
    (remove-hook 'pre-redisplay-functions #'toy-moments--note-file-draw)
    (toy-moments--reach "first-file-draw")))
(when (member "first-file-draw" toy-moments--pending)
  (add-hook 'pre-redisplay-functions #'toy-moments--note-file-draw))

(add-hook 'emacs-startup-hook
          (lambda ()
            (run-at-time 3 nil #'toy-moments--reach "settled")
            ;; A moment that never comes, such as a file that is never drawn, fails its checks
            (run-at-time 5 nil #'toy-moments--give-up)))
