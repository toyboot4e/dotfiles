;;; magit-hook-output.el --- Show the output of commit hooks in a buffer -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: vc, tools
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; `magit-hook-output-watch' shows the output that the hooks of a running commit print, such as pre-commit's, in the
;; buffer *magit-hook-output* while they run.  Its window closes as the message buffer opens, and stays when the commit
;; fails.
;;
;; The output is drawn as a terminal would, so that a hook manager that redraws its progress in place on a terminal
;; shows that way.  Through a pipe, which Magit may use, a hook manager prints a line for each change instead:
;; `magit-hook-output-managers' tells which one runs from the repository's hook configuration, and folds its lines
;; back into one row for each step.  It knows hk's.
;;
;; Call it with the process of a commit, such as from an advice around `magit-run-git-with-editor':
;;
;;   (define-advice magit-run-git-with-editor (:filter-return (process) hooks)
;;     (when (processp process)
;;       (magit-hook-output-watch process))
;;     process)

;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'subr-x)

(defgroup magit-hook-output nil
  "Show the output of commit hooks in a buffer."
  :group 'magit-extensions)

(defcustom magit-hook-output-managers
  '((hk :regexp "\\_<hk run\\_>" :fold magit-hook-output-fold-hk)
    (lefthook :regexp "\\_<lefthook\\_>")
    (pre-commit :regexp "\\_<pre-commit\\_>")
    (husky :regexp "\\_<husky\\_>"))
  "Hook managers, found by a regexp on the repository's hook commands.
Each is (NAME :regexp REGEXP [:fold FUNCTION]).  FUNCTION takes the rows of output that a pipe gets, and returns them as
the manager shows them on a terminal.  The hook commands are those that git's configuration names (hook.<name>.command)
and the pre-commit script of the hooks directory."
  :type '(alist :key-type symbol :value-type plist))

(defcustom magit-hook-output-display-action
  '((display-buffer-reuse-window display-buffer-at-bottom)
    (window-height . fit-window-to-buffer)
    (inhibit-same-window . t))
  "How the output buffer is displayed, as the ACTION of `display-buffer'."
  :type 'sexp)

(defcustom magit-hook-output-max-height 0.5
  "The most of the frame's height that the output window grows to."
  :type 'number)

(defface magit-hook-output-success '((t :inherit success))
  "Face of a step that passed.")

(defface magit-hook-output-failure '((t :inherit error))
  "Face of a step that failed.")

(defface magit-hook-output-warning '((t :inherit warning))
  "Face of a step that was aborted or skipped.")

(defface magit-hook-output-running '((t :inherit shadow))
  "Face of a step that runs.")

(defconst magit-hook-output-buffer "*magit-hook-output*")

(defvar magit-hook-output--rows nil
  "The rows the running commit's hooks have finished drawing, the last first.")

(defvar magit-hook-output--line ""
  "The row the hooks are drawing.")

(defvar magit-hook-output--pending ""
  "The start of a control sequence or CRLF that the next output completes.")

(defvar magit-hook-output--sync nil
  "Non-nil inside a synchronized update, which is shown only once it ends.")

(defvar magit-hook-output--manager nil
  "The hook manager of the running commit, an entry of `magit-hook-output-managers', or nil.")

(define-derived-mode magit-hook-output-mode special-mode "Hook-Output"
  "The output of a commit's hooks."
  (setq truncate-lines t))

(defun magit-hook-output--hook-commands ()
  "The commands that run as the hooks of the repository at `default-directory'."
  (with-temp-buffer
    (process-file "git" nil t nil "config" "--get-regexp" "^hook\\..*\\.command$")
    (let ((config (buffer-string)))
      (erase-buffer)
      (when (eq 0 (process-file "git" nil t nil "rev-parse" "--git-path" "hooks/pre-commit"))
        (let ((script (expand-file-name (string-trim (buffer-string)))))
          (erase-buffer)
          (when (file-readable-p script)
            (insert-file-contents script))))
      (concat config "\n" (buffer-string)))))

(defun magit-hook-output--detect ()
  "The entry of `magit-hook-output-managers' that runs the hooks at `default-directory', or nil."
  (when-let* ((commands (ignore-errors (magit-hook-output--hook-commands))))
    (seq-find (lambda (manager) (string-match-p (plist-get (cdr manager) :regexp) commands))
              magit-hook-output-managers)))

;;;###autoload
(defun magit-hook-output-watch (process)
  "Show the output of PROCESS, a commit, in a buffer until its message buffer opens."
  (process-put process 'magit-hook-output t)
  (setq magit-hook-output--rows nil magit-hook-output--line "" magit-hook-output--pending ""
        magit-hook-output--sync nil magit-hook-output--manager (magit-hook-output--detect))
  (let ((dir default-directory))
    (with-current-buffer (get-buffer-create magit-hook-output-buffer)
      (magit-hook-output-mode)
      (setq default-directory dir
            header-line-format (format " %s hooks" (or (car magit-hook-output--manager) "Commit")))
      (let ((inhibit-read-only t))
        (erase-buffer))))
  (add-function :before (process-filter process) #'magit-hook-output--output)
  (add-function :after (process-sentinel process) #'magit-hook-output--exit))

(defun magit-hook-output--output (process string)
  (when (process-get process 'magit-hook-output)
    (if (string-match-p "^WITH-EDITOR: " string)
        (progn (process-put process 'magit-hook-output nil)
               (magit-hook-output-hide))
      (magit-hook-output--feed string)
      (unless magit-hook-output--sync
        (magit-hook-output--show)))))

(defun magit-hook-output--feed (string)
  "Draw STRING into the rows as a terminal would.
A hook may redraw its progress in place: move the cursor up over its rows and erase each, then print them anew, all
inside a synchronized update."
  (let* ((s (concat magit-hook-output--pending string))
         (end (or (string-match "\\(?:\e\\(?:\\[[?0-9;]*\\)?\\|\r\\)\\'" s) (length s)))
         (start 0))
    (setq magit-hook-output--pending (substring s end)
          s (substring s 0 end))
    (while (string-match "\e\\[\\([?0-9;]*\\)\\([@-~]\\)\\|\r?\n\\|\r" s start)
      (let ((text (substring s start (match-beginning 0)))
            (seq (match-string 0 s))
            (param (match-string 1 s))
            (final (match-string 2 s)))
        (setq magit-hook-output--line (concat magit-hook-output--line text)
              start (match-end 0))
        (pcase final
          ('nil (unless (equal seq "\r")
                  (push magit-hook-output--line magit-hook-output--rows))
                (setq magit-hook-output--line ""))
          ("m" (setq magit-hook-output--line (concat magit-hook-output--line seq)))
          ("A" (dotimes (_ (max 1 (string-to-number param)))
                 (setq magit-hook-output--line (or (pop magit-hook-output--rows) ""))))
          ("K" (setq magit-hook-output--line ""))
          ((or "h" "l") (when (equal param "?2026")
                          (setq magit-hook-output--sync (equal final "h")))))))
    (setq magit-hook-output--line (concat magit-hook-output--line (substring s start)))))

(defconst magit-hook-output--hk-row
  "\\`\\(?:\\(?1:[^[:ascii:]]\\) \\|  \\)\\(?2:[^[:space:]]+\\)\\(?: [-–] \\(?3:.*\\)\\)?\\'"
  "A row of hk's progress through a pipe: a status or two spaces, the step, and a detail.")

(defun magit-hook-output--hk-face (status)
  (pcase status
    ("✔" 'magit-hook-output-success)
    ("✗" 'magit-hook-output-failure)
    ((or "⚠" "⏭") 'magit-hook-output-warning)
    (_ 'magit-hook-output-running)))

(defun magit-hook-output-fold-hk (rows)
  "Fold ROWS, hk's output through a pipe, into a row for each step, as hk shows them on a terminal.
Through a pipe, hk prints a row for each change of a step: its status (❯ ✔ ✗ ⚠), or a detail.  The rows from the first
blank one on, such as the output of the steps that failed, stay as they are."
  (let ((steps nil)                     ; (NAME STATUS DETAIL), the last first
        (rest rows))
    (while (and rest (string-match magit-hook-output--hk-row (car rest)))
      (let* ((status (match-string 1 (car rest)))
             (name (match-string 2 (car rest)))
             (detail (match-string 3 (car rest)))
             (step (or (assoc name steps) (car (push (list name nil nil) steps)))))
        (when status
          (setf (nth 1 step) status))
        ;; A step that starts keeps the detail it had, and one that ends shows its own
        (when (or detail (and status (not (equal status "❯"))))
          (setf (nth 2 step) detail)))
      (setq rest (cdr rest)))
    (append (mapcar (pcase-lambda (`(,name ,status ,detail))
                      (concat (propertize (or status " ") 'face (magit-hook-output--hk-face status))
                              " " name
                              (and detail (propertize (concat " – " detail) 'face 'shadow))))
                    (reverse steps))
            rest)))

(defun magit-hook-output--render ()
  "The rows to show: the output as a terminal shows it, folded for the hook manager."
  (let ((rows (mapcar (lambda (row) (let (ansi-color-context) (ansi-color-apply row)))
                      (reverse (if (string-empty-p magit-hook-output--line)
                                   magit-hook-output--rows
                                 (cons magit-hook-output--line magit-hook-output--rows)))))
        (fold (plist-get (cdr magit-hook-output--manager) :fold)))
    (if fold (funcall fold rows) rows)))

(defun magit-hook-output--show ()
  "Draw the rows into the output buffer, and display it."
  (when-let* ((buffer (get-buffer magit-hook-output-buffer)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (mapconcat #'identity (magit-hook-output--render) "\n"))))
    (when-let* ((window (display-buffer buffer magit-hook-output-display-action)))
      (fit-window-to-buffer window (floor (* magit-hook-output-max-height (frame-height))))
      (set-window-point window (with-current-buffer buffer (point-max))))))

(defun magit-hook-output--exit (process _event)
  (when (and (memq (process-status process) '(exit signal))
             (process-get process 'magit-hook-output))
    (process-put process 'magit-hook-output nil)
    (magit-hook-output--show)
    (when (zerop (process-exit-status process))
      (magit-hook-output-hide))))

(defun magit-hook-output-hide ()
  "Close the windows of the output buffer, which keeps the output."
  (interactive)
  (when-let* ((buffer (get-buffer magit-hook-output-buffer)))
    (dolist (window (get-buffer-window-list buffer nil t))
      (quit-window nil window))))

(provide 'magit-hook-output)

;;; magit-hook-output.el ends here
