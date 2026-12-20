;;; markdown-appear.el --- Show hidden Markdown markup at point -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (markdown-mode "2.6"))
;; Keywords: wp, convenience
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; `markdown-appear-mode' hides the markup of a `markdown-mode' buffer and shows that of the inline element at point,
;; such as **bold**, `code' or a link, as `org-appear' does for Org.
;;
;; Headings, list markers and code block fences can keep their markup while the rest hides: see
;; `markdown-appear-keep-headings', `markdown-appear-keep-list-markers' and `markdown-appear-keep-code-fences'.

;;; Code:

(require 'markdown-mode)

(defgroup markdown-appear nil
  "Show hidden Markdown markup at point."
  :group 'markdown)

(defcustom markdown-appear-keep-headings nil
  "Whether headings keep their # while markup hides."
  :type 'boolean)

(defcustom markdown-appear-keep-list-markers nil
  "Whether list items keep their marker while markup hides, rather than a bullet."
  :type 'boolean)

(defcustom markdown-appear-keep-code-fences nil
  "Whether code blocks keep their fence lines while markup hides."
  :type 'boolean)

(defcustom markdown-appear-inline-faces
  '(markdown-markup-face markdown-bold-face markdown-italic-face markdown-strike-through-face
    markdown-inline-code-face markdown-link-face markdown-missing-link-face markdown-url-face
    markdown-plain-url-face markdown-link-title-face markdown-reference-face
    markdown-footnote-marker-face markdown-highlighting-face markdown-line-break-face)
  "The faces of inline elements and of their markup.
The text around point that has one of them, or hidden markup, makes up the element whose markup shows."
  :type '(repeat face))

(defvar markdown-appear-mode)

(defvar-local markdown-appear--overlay nil
  "The overlay that shows the markup of the inline element at point.")

(defvar-local markdown-appear--hid-markup nil
  "Whether `markdown-appear-mode' turned on markup hiding, to turn it off again.")

(defun markdown-appear--keep-heading-markup (fn &rest args)
  (if (and markdown-appear-mode markdown-appear-keep-headings)
      (let ((markdown-hide-markup nil))
        (apply fn args))
    (apply fn args)))

(defun markdown-appear--keep-list-markup (fn &rest args)
  (if (and markdown-appear-mode markdown-appear-keep-list-markers)
      (let ((markdown-hide-markup nil))
        (apply fn args))
    (apply fn args)))

(defconst markdown-appear--fence-properties
  '(markdown-gfm-block-begin markdown-gfm-block-end markdown-tilde-fence-begin markdown-tilde-fence-end)
  "The text properties that `markdown-mode' marks the fence lines of code blocks with.")

(defun markdown-appear--show-fences (limit)
  "Show the fence lines from point to LIMIT, which `markdown-mode' hides with the markup.
A font-lock matcher that runs after those of `markdown-mode', and matches nothing."
  (when markdown-appear-keep-code-fences
    (while (< (point) limit)
      (let ((bol (point))
            (eol (line-end-position)))
        (when (seq-some (lambda (prop) (text-property-not-all bol eol prop nil))
                        markdown-appear--fence-properties)
          (remove-list-of-text-properties bol (min (1+ eol) (point-max)) '(invisible))))
      (forward-line 1)))
  nil)

(advice-add 'markdown-fontify-headings :around #'markdown-appear--keep-heading-markup)
(advice-add 'markdown-fontify-list-items :around #'markdown-appear--keep-list-markup)

(defun markdown-appear--inline-p (pos)
  "Whether POS is in an inline element or its markup."
  (or (memq 'markdown-markup (ensure-list (get-text-property pos 'invisible)))
      (seq-some (lambda (face) (memq face markdown-appear-inline-faces))
                (ensure-list (get-text-property pos 'face)))))

(defun markdown-appear--show-at-point ()
  "Show the markup of the inline element at point, and hide that of the one shown before."
  (let* ((bol (line-beginning-position))
         (eol (line-end-position))
         (pos (progn
                (when jit-lock-mode
                  (jit-lock-fontify-now bol (min (1+ eol) (point-max))))
                (cond ((markdown-appear--inline-p (point)) (point))
                      ((and (> (point) bol) (markdown-appear--inline-p (1- (point))))
                       (1- (point)))))))
    (if (not pos)
        (when markdown-appear--overlay
          (delete-overlay markdown-appear--overlay))
      (let ((beg pos)
            (end (1+ pos)))
        (while (and (> beg bol) (markdown-appear--inline-p (1- beg)))
          (setq beg (1- beg)))
        (while (and (< end eol) (markdown-appear--inline-p end))
          (setq end (1+ end)))
        (unless markdown-appear--overlay
          (setq markdown-appear--overlay (make-overlay beg end))
          ;; Overlays win over text properties, and this symbol is not in the invisibility spec
          (overlay-put markdown-appear--overlay 'invisible 'markdown-appear))
        (move-overlay markdown-appear--overlay beg end (current-buffer))))))

;;;###autoload
(define-minor-mode markdown-appear-mode
  "Hide Markdown markup, and show that of the inline element at point."
  :lighter nil
  (cond
   (markdown-appear-mode
    (unless markdown-hide-markup
      (setq markdown-appear--hid-markup t)
      (markdown-toggle-markup-hiding 1))
    (add-hook 'post-command-hook #'markdown-appear--show-at-point nil t)
    (font-lock-add-keywords nil '((markdown-appear--show-fences)) 'append)
    (font-lock-flush))
   (t
    (remove-hook 'post-command-hook #'markdown-appear--show-at-point t)
    (font-lock-remove-keywords nil '((markdown-appear--show-fences)))
    (when markdown-appear--overlay
      (delete-overlay markdown-appear--overlay)
      (setq markdown-appear--overlay nil))
    (if markdown-appear--hid-markup
        (progn
          (setq markdown-appear--hid-markup nil)
          (markdown-toggle-markup-hiding 0))
      (font-lock-flush)))))

(provide 'markdown-appear)

;;; markdown-appear.el ends here
