;;; emacs-probe.el --- Helpers that bin/emacs-probe loads into its Emacs  -*- lexical-binding: t -*-

(require 'cl-lib)

(defvar emacs-probe-org (expand-file-name "editor/emacs-leaf/init.org"
                                          (file-name-directory
                                           (directory-file-name
                                            (file-name-directory load-file-name)))))

(defconst emacs-probe-defining-forms
  '(defun defmacro defsubst defvar defvar-local defconst defcustom defface defvar-keymap
    define-advice cl-defun cl-defmacro cl-defmethod cl-defgeneric define-minor-mode
    define-derived-mode transient-define-prefix transient-define-suffix)
  "The top-level forms that `emacs-probe-reload' evaluates.")

(defun emacs-probe--elisp-of-org (file)
  "The Elisp that FILE would tangle into init.el, without writing it."
  (with-temp-buffer
    (insert-file-contents file)
    (delay-mode-hooks (org-mode))
    (let (bodies)
      (org-babel-map-src-blocks nil
        (let ((tangle (cdr (assq :tangle (nth 2 (org-babel-get-src-block-info 'light))))))
          (when (and (member lang '("elisp" "emacs-lisp")) (equal tangle "yes"))
            (push body bodies))))
      (string-join (nreverse bodies) "\n"))))

(defun emacs-probe--forms (string)
  (with-temp-buffer
    (insert string)
    (goto-char (point-min))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file))
      (nreverse forms))))

(defun emacs-probe--reload-form (form counts)
  "Evaluate FORM if it defines something, as `eval-defun' does, or the definitions in it.
Descend into `progn' and into `with-eval-after-load' of a feature already loaded."
  (pcase form
    (`(progn . ,body)
     (dolist (f body) (emacs-probe--reload-form f counts)))
    (`(with-eval-after-load ',feature . ,body)
     (when (featurep feature)
       (dolist (f body) (emacs-probe--reload-form f counts))))
    (`(,(pred (lambda (head) (memq head emacs-probe-defining-forms))) . ,_)
     (condition-case err
         (progn (eval (elisp--eval-defun-1 (macroexpand form)) t)
                (cl-incf (car counts)))
       (error (push (format "%S: %s" (cadr form) (error-message-string err)) (cdr counts)))))))

(defun emacs-probe-reload ()
  "Evaluate again the definitions of init.org, and return how many, with errors."
  (require 'org)
  (require 'ob-core)
  (let ((counts (list 0)))
    (dolist (form (emacs-probe--forms (emacs-probe--elisp-of-org emacs-probe-org)))
      (emacs-probe--reload-form form counts))
    (format "%d definitions%s" (car counts)
            (if (cdr counts) (concat ", errors:\n" (string-join (reverse (cdr counts)) "\n")) ""))))

(defmacro emacs-probe-bench (n &rest body)
  "Run BODY N times after a warm-up run, and return the median and the fastest time in ms."
  (declare (indent 1))
  `(let (times)
     ,@body
     (dotimes (_ ,n)
       (let ((start (float-time)))
         ,@body
         (push (* 1000 (- (float-time) start)) times)))
     (setq times (sort times #'<))
     (format "median %.1f ms, min %.1f ms, n %d" (nth (/ (length times) 2) times) (car times) ,n)))

(provide 'emacs-probe)
