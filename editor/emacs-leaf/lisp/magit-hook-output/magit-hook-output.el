;;; magit-hook-output.el --- Show the output of commit hooks in a band -*- lexical-binding: t -*-

;; Author: toyboot4e
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (posframe "1.4"))
;; Keywords: vc, tools
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; `magit-hook-output-watch' shows the output that the hooks of a running
;; commit print, such as pre-commit's, in a full-width band near the top of
;; the frame, redrawn in place as a terminal would.  The band closes as the
;; message buffer opens, and stays up until the next key if the commit fails.
;;
;; Call it with the process of a commit, such as from an advice around
;; `magit-run-git-with-editor':
;;
;;   (define-advice magit-run-git-with-editor (:filter-return (process) hooks)
;;     (when (processp process)
;;       (magit-hook-output-watch process))
;;     process)

;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'color)
(require 'posframe)

(defgroup magit-hook-output nil
  "Show the output of commit hooks in a band."
  :group 'magit-extensions)

(defcustom magit-hook-output-title " hooks "
  "The title of the rule above the band."
  :type 'string)

(defcustom magit-hook-output-top 0.25
  "How far down the frame the band starts, as a fraction of its height."
  :type 'number)

(defcustom magit-hook-output-ignore-regexp "\\`hint: "
  "Rows of output that the band leaves out, besides blank ones."
  :type 'regexp)

(defconst magit-hook-output--buffer " *magit-hook-output*")

(defvar magit-hook-output--rows nil
  "The rows the running commit's hooks have finished drawing, the last first.")

(defvar magit-hook-output--line ""
  "The row the hooks are drawing.")

(defvar magit-hook-output--pending ""
  "The start of a control sequence or CRLF that the next output completes.")

(defvar magit-hook-output--sync nil
  "Non-nil inside a synchronized update, which is shown only once it ends.")

(defvar magit-hook-output--width 0
  "The widest row so far: the indent follows it, so that rows don't shift sideways.")

;;;###autoload
(defun magit-hook-output-watch (process)
  "Show the output of PROCESS, a commit, in a band until its message buffer opens."
  (process-put process 'magit-hook-output t)
  (setq magit-hook-output--rows nil magit-hook-output--line "" magit-hook-output--pending ""
        magit-hook-output--sync nil magit-hook-output--width 0)
  (add-function :before (process-filter process) #'magit-hook-output--output)
  (add-function :after (process-sentinel process) #'magit-hook-output--exit))

(defun magit-hook-output--output (process string)
  (when (process-get process 'magit-hook-output)
    (if (string-match-p "^WITH-EDITOR: " string)
        (progn (process-put process 'magit-hook-output nil)
               (magit-hook-output-hide))
      (magit-hook-output--feed string)
      (when (and (not magit-hook-output--sync) (posframe-workable-p))
        (magit-hook-output--show)))))

(defun magit-hook-output--feed (string)
  "Draw STRING into the rows as a terminal would.
A hook may redraw its progress in place: move the cursor up over its rows and
erase each, then print them anew, all inside a synchronized update."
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

(defun magit-hook-output--background ()
  "A light tint of the theme's `highlight' over the default background."
  (let ((bg (color-name-to-rgb (face-background 'default nil t)))
        (tint (color-name-to-rgb (face-background 'highlight nil t))))
    (if (and bg tint)
        (apply #'color-rgb-to-hex
               (append (cl-mapcar (lambda (b c) (+ (* 0.93 b) (* 0.07 c))) bg tint) '(2)))
      (face-background 'header-line nil t))))

(defun magit-hook-output--poshandler (info)
  ;; Top-anchored, so that a row stays put as rows are added or removed below it
  (cons 0 (floor (* magit-hook-output-top (plist-get info :parent-frame-height)))))

(defun magit-hook-output--title (width)
  "A rule WIDTH columns wide with `magit-hook-output-title' at its center."
  (let* ((title magit-hook-output-title)
         (left (/ (- width (string-width title)) 2))
         (right (- width left (string-width title) 1)))
    (concat (propertize (make-string (max 0 left) ?\u2500) 'face 'shadow)
            title
            (propertize (make-string (max 0 right) ?\u2500) 'face 'shadow))))

(defun magit-hook-output--show ()
  "Show the rows as a full-width band, indented together so that the widest so far is centered,
under a titled rule and above a blank line."
  (let* ((max-rows (/ (frame-height) 2))
         (rows (last (seq-remove (lambda (row)
                                   (or (string-blank-p row)
                                       (string-match-p magit-hook-output-ignore-regexp row)))
                                 (mapcar (lambda (row) (let (ansi-color-context)
                                                         (ansi-color-apply row)))
                                         (reverse (cons magit-hook-output--line
                                                        magit-hook-output--rows))))
                     max-rows))
         (width (frame-width)))
    (when rows
      (setq magit-hook-output--width
            (apply #'max magit-hook-output--width (mapcar #'string-width rows)))
      (let ((indent (make-string (max 1 (/ (- width magit-hook-output--width) 2)) ?\s)))
        (with-current-buffer (get-buffer-create magit-hook-output--buffer)
          (erase-buffer)
          (insert (magit-hook-output--title width) "\n"
                  (mapconcat (lambda (row) (concat indent row)) rows "\n") "\n ")))
      (posframe-show magit-hook-output--buffer
                     :poshandler #'magit-hook-output--poshandler
                     :width width :min-width width
                     :max-height (+ 2 max-rows)
                     :background-color (magit-hook-output--background)
                     :foreground-color (face-foreground 'default nil t)
                     :lines-truncate t))))

(defun magit-hook-output--exit (process _event)
  (when (and (memq (process-status process) '(exit signal))
             (process-get process 'magit-hook-output))
    (process-put process 'magit-hook-output nil)
    (if (zerop (process-exit-status process))
        (magit-hook-output-hide)
      (add-hook 'pre-command-hook #'magit-hook-output-hide))))

(defun magit-hook-output-hide ()
  "Hide the band."
  (interactive)
  (remove-hook 'pre-command-hook #'magit-hook-output-hide)
  (when (get-buffer magit-hook-output--buffer)
    (posframe-hide magit-hook-output--buffer)))

(provide 'magit-hook-output)

;;; magit-hook-output.el ends here
