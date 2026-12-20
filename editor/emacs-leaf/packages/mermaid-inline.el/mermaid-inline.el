;;; mermaid-inline.el --- Show Mermaid blocks as images in Markdown and Org -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: multimedia, wp
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; `mermaid-inline-mode' shows the mermaid blocks of a Markdown or Org buffer as the images that a Mermaid CLI renders,
;; and the code of the block that the cursor enters, as `org-fragtog' does for LaTeX.  A new or edited block renders
;; once the cursor is off it.  An Org block with :file is left to `ob-mermaid', whose result shows as an image.
;;
;; Images are cached by their code, theme and scale in `mermaid-inline-cache-directory'.  `mermaid-inline-show-function'
;; and `mermaid-inline-hide-function' show them in other ways than an overlay with an image, such as with a terminal's
;; graphics protocol.

;;; Code:

(defgroup mermaid-inline nil
  "Show Mermaid blocks as images."
  :group 'multimedia)

(defcustom mermaid-inline-command '("mmdc")
  "The Mermaid CLI and its first arguments, which take those of mmdc after them."
  :type '(repeat string))

(defcustom mermaid-inline-cache-directory (locate-user-emacs-file "mermaid-inline/")
  "Where the rendered images are cached."
  :type 'directory)

(defcustom mermaid-inline-scale-function #'mermaid-inline-scale
  "A function that returns the scale to render at."
  :type 'function)

(defcustom mermaid-inline-show-function #'mermaid-inline-show-image
  "A function that shows the PNG file over the text from BEG to END.
It is called with BEG, END and the file, and returns the overlays it shows the image with."
  :type 'function)

(defcustom mermaid-inline-hide-function #'delete-overlay
  "A function that removes an overlay that `mermaid-inline-show-function' returned."
  :type 'function)

(defcustom mermaid-inline-reveal-predicate #'always
  "A function that says whether the block that the cursor is on shows its code.
It is called after each command."
  :type 'function)

(defconst mermaid-inline-markdown-regexp
  "^\\([`~]\\{3,\\}\\)[ \t]*mermaid[ \t]*\n\\(?2:\\(?:.*\n\\)*?\\)\\1[ \t]*$")

(defconst mermaid-inline-org-regexp
  "^[ \t]*#\\+begin_src[ \t]+mermaid\\(?3:[ \t].*\\)?\n\\(?2:\\(?:.*\n\\)*?\\)[ \t]*#\\+end_src[ \t]*$")

(defvar mermaid-inline-mode)

(defvar-local mermaid-inline--revealed nil
  "The start of the block whose code is shown while the cursor is in it.")

(defvar-local mermaid-inline--changed nil
  "The text changed since the last command, as a pair of markers, or nil.")

(defun mermaid-inline-scale ()
  "The scale that gives Mermaid's 16px font the size of the text, in pixels of the screen.
A monospace cell is 0.6 em wide."
  (if (display-graphic-p)
      (/ (round (* 100 (/ (* (frame-char-width) (frame-scale-factor)) 9.6))) 100.0)
    2))

(defun mermaid-inline-show-image (beg end png)
  "Show PNG over the text from BEG to END with an overlay, and return it in a list."
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'display (create-image png nil nil :max-width (window-body-width nil t)))
    (list ov)))

(defun mermaid-inline-render (code callback)
  "Call CALLBACK with the PNG that CODE renders to, cached by CODE, the theme and the scale."
  (let* ((theme (if (eq (frame-parameter nil 'background-mode) 'dark) "dark" "default"))
         (scale (number-to-string (funcall mermaid-inline-scale-function)))
         (base (expand-file-name (secure-hash 'sha1 (concat theme " " scale "\n" code))
                                 mermaid-inline-cache-directory))
         (png (concat base ".png")))
    (if (file-exists-p png)
        (funcall callback png)
      (make-directory mermaid-inline-cache-directory t)
      (with-temp-file (concat base ".mmd") (insert code))
      (let ((errors (generate-new-buffer " *mermaid-inline*")))
        (make-process
         :name "mermaid-inline" :buffer errors :noquery t :connection-type 'pipe
         :command (append mermaid-inline-command
                          (list "--quiet" "-i" (concat base ".mmd") "-o" (concat base ".tmp.png")
                                "-t" theme "-b" "transparent" "-s" scale))
         :sentinel
         (lambda (proc _event)
           (unless (process-live-p proc)
             (if (and (zerop (process-exit-status proc)) (file-exists-p (concat base ".tmp.png")))
                 (progn (rename-file (concat base ".tmp.png") png t)
                        (funcall callback png))
               (message "mermaid-inline: %s"
                        (with-current-buffer errors
                          (car (string-lines (string-trim (buffer-string)) t)))))
             (kill-buffer errors))))))))

(defun mermaid-inline--overlays (beg end)
  (seq-filter (lambda (ov) (overlay-get ov 'mermaid-inline)) (overlays-in beg end)))

(defun mermaid-inline--remove (ov)
  (funcall mermaid-inline-hide-function ov))

(defun mermaid-inline--show (beg end png)
  (dolist (ov (funcall mermaid-inline-show-function beg end png))
    (overlay-put ov 'mermaid-inline t)))

(defun mermaid-inline--regexp ()
  (if (derived-mode-p 'org-mode) mermaid-inline-org-regexp mermaid-inline-markdown-regexp))

(defun mermaid-inline--matched ()
  "The end and the code of the block that the last search matched, unless babel renders it."
  (unless (and (match-beginning 3) (string-match-p ":file\\_>" (match-string 3)))
    (cons (match-end 0) (match-string-no-properties 2))))

(defun mermaid-inline--block-at (beg)
  "The end and the code of the block that starts at BEG."
  (save-excursion
    (goto-char beg)
    (let ((case-fold-search t))
      (and (looking-at (mermaid-inline--regexp)) (mermaid-inline--matched)))))

(defun mermaid-inline-preview (&optional from to)
  "Show the blocks that start between FROM and TO as images, but the one at point."
  (let ((buffer (current-buffer))
        (regexp (mermaid-inline--regexp))
        (case-fold-search t)
        blocks)
    (save-excursion
      (goto-char (or from (point-min)))
      (while (and (re-search-forward regexp nil t)
                  (or (null to) (< (match-beginning 0) to)))
        (when-let* ((block (mermaid-inline--matched)))
          (push (list (copy-marker (match-beginning 0)) (car block) (cdr block)) blocks))))
    (pcase-dolist (`(,beg ,end ,code) blocks)
      (unless (mermaid-inline--overlays beg end)
        (mermaid-inline-render
         code
         (lambda (png)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (pcase (mermaid-inline--block-at beg)
                 ((and `(,end . ,(pred (equal code)))
                       (guard (and mermaid-inline-mode
                                   (null (mermaid-inline--overlays beg end)))))
                  (if (<= beg (point) end)
                      (setq mermaid-inline--revealed beg)
                    (mermaid-inline--show beg end png))))))))))))

(defun mermaid-inline--after-change (beg end _length)
  ;; The preview of a deleted block stays as an empty overlay, and would pass for the preview of a block inserted there
  (dolist (ov (mermaid-inline--overlays beg end))
    (when (= (overlay-start ov) (overlay-end ov))
      (mermaid-inline--remove ov)))
  (if mermaid-inline--changed
      (progn
        (set-marker (car mermaid-inline--changed) (min beg (car mermaid-inline--changed)))
        (set-marker (cdr mermaid-inline--changed) (max end (cdr mermaid-inline--changed))))
    (setq mermaid-inline--changed (cons (copy-marker beg) (copy-marker end)))))

(defun mermaid-inline--preview-changed (beg end)
  "Preview the blocks that the text between BEG and END is part of, but the one at point.
That one waits until the cursor leaves it, so that the CLI does not run for each key."
  (let ((here (point))
        (case-fold-search t))
    (save-excursion
      (goto-char beg)
      (end-of-line)
      ;; The block may start above. perf: find its first line by a word rather than by the regexp
      (let ((above (save-excursion
                     (and (search-backward "mermaid" nil t) (line-beginning-position)))))
        (goto-char (if (and above (>= (or (car (mermaid-inline--block-at above)) 0) beg))
                       above
                     (line-beginning-position))))
      (while (search-forward "mermaid" (save-excursion (goto-char end) (line-end-position)) t)
        (let* ((start (line-beginning-position))
               (stop (car (mermaid-inline--block-at start))))
          (cond
           ((null stop))
           ((<= start here stop) (setq mermaid-inline--revealed (copy-marker start)))
           (t (mermaid-inline-preview start (1+ start))))
          (goto-char (max (point) (or stop 0))))))))

(defun mermaid-inline--post-command ()
  (when mermaid-inline--changed
    (pcase-let ((`(,beg . ,end) mermaid-inline--changed))
      (setq mermaid-inline--changed nil)
      (save-match-data (mermaid-inline--preview-changed beg end))))
  (when-let* ((beg mermaid-inline--revealed)
              ((not (when-let* ((end (car (mermaid-inline--block-at beg))))
                      (<= beg (point) end)))))
    (setq mermaid-inline--revealed nil)
    (mermaid-inline-preview beg (1+ beg)))
  (when (funcall mermaid-inline-reveal-predicate)
    (dolist (ov (mermaid-inline--overlays (line-beginning-position) (1+ (line-end-position))))
      (when (<= (overlay-start ov) (point) (overlay-end ov))
        (setq mermaid-inline--revealed (copy-marker (overlay-start ov)))
        (mermaid-inline--remove ov)))))

;;;###autoload
(define-minor-mode mermaid-inline-mode
  "Show the Mermaid blocks of the buffer as images, but the one at point."
  :lighter nil
  (if mermaid-inline-mode
      (progn
        (add-hook 'post-command-hook #'mermaid-inline--post-command nil t)
        (add-hook 'after-change-functions #'mermaid-inline--after-change nil t)
        (add-hook 'after-save-hook #'mermaid-inline-preview nil t)
        (mermaid-inline-preview))
    (remove-hook 'post-command-hook #'mermaid-inline--post-command t)
    (remove-hook 'after-change-functions #'mermaid-inline--after-change t)
    (remove-hook 'after-save-hook #'mermaid-inline-preview t)
    (setq mermaid-inline--revealed nil)
    (mapc #'mermaid-inline--remove (mermaid-inline--overlays (point-min) (point-max)))))

(provide 'mermaid-inline)

;;; mermaid-inline.el ends here
