;;; bundle.el --- Bundle Nix-built Emacs packages for init.org -*- lexical-binding: t -*-

;; Usage: emacs --batch -Q -l bundle.el -f toy-bundle-build DEPS OUT
;;
;; DEPS is the `deps' tree of `emacsWithPackages'. OUT gets:
;; - lisp/: links to the Lisp files of every package that ships nothing else
;; - builtin/: links to what the builtin dirs on `load-path' hold, so that one dir replaces them
;;   (`toy-bundle-builtin')
;; - autoloads.el: every package's autoloads, plus the `load-path', native code and Info
;;   entries for the bundle. It also tells package.el about the bundle: its packages count as
;;   activated, so `package-installed-p' is true for them, and `package-directory-list' points
;;   at them for when package.el resolves the dependencies of a package it installs.
;;
;; Packages with data files or subdirectories keep their own dir, since they look for those
;; next to their own files, unless no code of theirs asks where it is: then these are tests,
;; pictures of the manual and the like. So do packages whose file names clash, and packages that replace
;; a builtin library: init.org puts those in front of the builtin dirs (`toy-bundle-front').
;;
;; Like package.el, the bundle leaves out a package that Emacs has built in unless another
;; package requires a newer version: Nix pulls in every dependency, builtin or not.

(require 'cl-lib)
(require 'rx)
(require 'subr-x)
(require 'finder-inf)

(defconst toy-bundle-allowed
  (rx (or (seq "." (or "el" "elc" "info" "md" "org" "texi" "license") eos)
          (seq bos (or "dir" "news" "NEWS" "AUTHORS.md" "ChangeLog" "UNLICENSE") eos)
          (seq bos (or "README" "LICENSE" "COPYING")))))

(defconst toy-bundle-own-dir
  (rx (or "load-file-name" "load-true-file-name" "buffer-file-name" "macroexp-file-name"
          "locate-library" "locate-file" "find-library" "symbol-file" "load-path" "load-history"
          "package-desc-dir" "package-user-dir" "package-directory-list"))
  "What code uses to find the files next to it.")

(defun toy-bundle--unused-files-p (pkg)
  "Whether PKG, a dir and its files, has no use for its files other than Lisp.
A subdirectory with Lisp may hold a library, named like \"lib/foo\", unless it has the tests."
  (cl-every (lambda (f)
              (let ((path (expand-file-name f (car pkg))))
                (cond
                 ((file-directory-p path)
                  (or (member f '("test" "tests"))
                      (null (directory-files-recursively path "\\.elc?\\'"))))
                 ((string-suffix-p "-autoloads.el" f))
                 ((string-suffix-p ".el" f)
                  (with-temp-buffer
                    (insert-file-contents path)
                    (not (re-search-forward toy-bundle-own-dir nil t))))
                 (t))))
            (cdr pkg)))

(defconst toy-bundle-load-path-form
  '(add-to-list 'load-path
                (or (and load-file-name (directory-file-name (file-name-directory load-file-name)))
                    (car load-path)))
  "The form each package's autoloads file uses to put its own dir on `load-path'.")

(defun toy-bundle--lisp-p (file)
  (string-match-p "\\.elc?\\'" file))

(defun toy-bundle--read-forms (file)
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    ;; `#$' reads as `load-file-name'
    (let ((load-file-name file)
          forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file))
      (nreverse forms))))

(defun toy-bundle--name (dir)
  (let ((name (file-name-nondirectory (directory-file-name dir))))
    (and (string-match "\\`\\(.+\\)-[^-]+\\'" name)
         (intern (match-string 1 name)))))

(defun toy-bundle--required-versions (pkgs)
  "Map each package name to the highest version that PKGS require of it."
  (let ((required (make-hash-table :test 'eq)))
    (dolist (pkg pkgs)
      (dolist (f (cdr pkg))
        (when (string-suffix-p "-pkg.el" f)
          (let ((reqs (nth 4 (car (toy-bundle--read-forms (expand-file-name f (car pkg)))))))
            (dolist (req (if (eq (car-safe reqs) 'quote) (cadr reqs) reqs))
              (let ((version (version-to-list (or (cadr req) "0")))
                    (old (gethash (car req) required)))
                (when (or (null old) (version-list-< old version))
                  (puthash (car req) version required))))))))
    required))

(defun toy-bundle--link-builtins (out)
  "Link into OUT what the builtin dirs on `load-path' hold, in `load-path' order.
The first dir with a library wins all of its files, as `load' takes its first dir that has
any of the suffixes; links to subdirs keep names like \"semantic/db\" loadable."
  (let ((root (file-name-as-directory (expand-file-name lisp-directory)))
        (owners (make-hash-table :test 'equal)))
    (make-directory out t)
    (dolist (dir load-path)
      (setq dir (file-name-as-directory (expand-file-name dir)))
      (when (string-prefix-p root dir)
        (dolist (f (directory-files dir nil "\\`[^.]"))
          (let* ((path (expand-file-name f dir))
                 (key (if (file-directory-p path)
                          (concat f "/")
                        (replace-regexp-in-string "\\.elc?\\(?:\\.gz\\)?\\'" "" f))))
            (when (equal (with-memoization (gethash key owners) dir) dir)
              (make-symbolic-link path (expand-file-name f out)))))))))

(defun toy-bundle-build ()
  (let* ((deps (file-name-as-directory (pop command-line-args-left)))
         (out (file-name-as-directory (pop command-line-args-left)))
         (elpa (expand-file-name "share/emacs/site-lisp/elpa/" deps))
         (native (expand-file-name "share/emacs/native-lisp/" deps))
         (lisp (expand-file-name "lisp/" out))
         (builtin (expand-file-name "builtin/" out))
         (owners (make-hash-table :test 'equal))
         pkgs flat kept front)
    (dolist (dir (directory-files elpa t "\\`[^.]"))
      (when (and (file-directory-p dir) (directory-files dir nil "-pkg\\.el\\'"))
        (push (cons (file-name-as-directory dir) (directory-files dir nil "\\`[^.]")) pkgs)))
    (setq pkgs (nreverse pkgs))
    (let ((required (toy-bundle--required-versions pkgs)))
      (setq pkgs (cl-remove-if
                  (lambda (pkg)
                    (when-let* ((name (toy-bundle--name (car pkg)))
                                (builtin (cdr (assq name package--builtins))))
                      (not (version-list-< (aref builtin 0)
                                           (or (gethash name required) '(0))))))
                  pkgs)))
    (dolist (pkg pkgs)
      (dolist (f (cdr pkg))
        (when (toy-bundle--lisp-p f)
          (cl-pushnew (car pkg) (gethash (file-name-sans-extension f) owners) :test #'equal))))
    (dolist (pkg pkgs)
      (cond
       ((assq (toy-bundle--name (car pkg)) package--builtins)
        (push (car pkg) front))
       ((and (cl-every (lambda (f)
                         (or (not (toy-bundle--lisp-p f))
                             (null (cdr (gethash (file-name-sans-extension f) owners)))))
                       (cdr pkg))
             (or (cl-every (lambda (f)
                             (and (string-match-p toy-bundle-allowed f)
                                  (not (file-directory-p (expand-file-name f (car pkg))))))
                           (cdr pkg))
                 (toy-bundle--unused-files-p pkg)))
        (push pkg flat))
       (t (push (car pkg) kept))))
    (setq flat (nreverse flat) kept (nreverse kept) front (nreverse front))
    (make-directory lisp t)
    (dolist (pkg flat)
      (dolist (f (cdr pkg))
        (when (toy-bundle--lisp-p f)
          (make-symbolic-link (file-truename (expand-file-name f (car pkg)))
                              (expand-file-name f lisp)))))
    (toy-bundle--link-builtins builtin)
    (let ((file (expand-file-name "autoloads.el" out))
          (info (cl-remove-if-not (lambda (dir) (file-exists-p (expand-file-name "dir" dir)))
                                  (mapcar #'car pkgs)))
          (print-length nil)
          (print-level nil))
      (with-temp-file file
        (insert ";;; autoloads.el --- Generated by bundle.el -*- lexical-binding: t -*-\n\n")
        (prin1 `(defvar toy-bundle-front ',front
                  "Bundle dirs of packages that replace a builtin library.")
               (current-buffer))
        (insert "\n")
        (prin1 `(defvar toy-bundle-builtin
                  ',(cons (file-name-as-directory (expand-file-name lisp-directory))
                          (directory-file-name builtin))
                  "The `lisp-directory' that the bundle's builtin dir mirrors, and that dir.")
               (current-buffer))
        (insert "\n")
        (prin1 `(setq package-activated-list
                      (append ',(delq nil (mapcar (lambda (pkg) (toy-bundle--name (car pkg))) pkgs))
                              package-activated-list)
                      package-directory-list (list ,(directory-file-name elpa)))
               (current-buffer))
        (insert "\n")
        (prin1 `(setq load-path
                      (append ',(mapcar #'directory-file-name (append front (list lisp) kept))
                              load-path))
               (current-buffer))
        (insert "\n")
        (when (file-directory-p native)
          (prin1 `(when (boundp 'native-comp-eln-load-path)
                    ;; After the user's eln-cache, which JIT compilation writes to
                    (setcdr native-comp-eln-load-path
                            (cons ,native (cdr native-comp-eln-load-path))))
                 (current-buffer))
          (insert "\n"))
        (when info
          (prin1 `(with-eval-after-load 'info
                    (info-initialize)
                    (dolist (dir ',(mapcar #'directory-file-name info))
                      (add-to-list 'Info-directory-list dir)))
                 (current-buffer))
          (insert "\n"))
        (dolist (pkg pkgs)
          (dolist (f (cdr pkg))
            (when (string-suffix-p "-autoloads.el" f)
              (let ((path (expand-file-name f (car pkg))))
                (prin1 `(let ((load-file-name ,path)
                              (load-true-file-name ,path))
                          ,@(cl-remove toy-bundle-load-path-form (toy-bundle--read-forms path)
                                       :test #'equal))
                       (current-buffer))
                (insert "\n"))))))
      (byte-compile-file file))))

;;; bundle.el ends here
