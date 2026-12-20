;;; evil-block-ghost.el --- Preview a Visual Block insertion on every line -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (evil "1.15"))
;; Keywords: emulations, convenience
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; `evil-block-ghost-insert' inserts into the first line of a Visual Block, and shows what is typed on its other lines
;; as you type, like multiple cursors.  Text typed at the end of the line goes to the end of every line. The edit
;; applies to the other lines on leaving Insert state, as one undo step.  Bind it in place of `evil-insert':
;;
;;   (keymap-set evil-visual-state-map "I" #'evil-block-ghost-insert)

;;; Code:

(require 'cl-lib)
(require 'evil)

(defgroup evil-block-ghost nil
  "Preview a Visual Block insertion on every line."
  :group 'evil)

(defvar-local evil-block-ghost--template nil)

(defface evil-block-ghost '((t :inherit shadow))
  "Face of the edit that the other lines of a block insertion preview."
  :group 'evil-block-ghost)

;;;###autoload
(defun evil-block-ghost-insert ()
  "Insert into the first line of a Visual Block, and into the others on exit.
Elsewhere, `evil-insert'."
  (interactive)
  (if (not (and (evil-visual-state-p) (eq (evil-visual-type) 'block)))
      (call-interactively #'evil-insert)
    (let* ((range (evil-visual-range))
           (beg (evil-range-beginning range))
           (end (evil-range-end range))
           (col (min (evil-column beg) (evil-column end)))
           (lines (- (line-number-at-pos end) (line-number-at-pos beg))))
      (evil-exit-visual-state)
      (goto-char beg)
      (move-to-column col)
      (let ((pt (point)) (lend (line-end-position)) ghosts)
        (save-excursion
          (dotimes (_ lines)
            (forward-line 1)
            (move-to-column col)
            (push (make-overlay (point) (line-end-position)) ghosts)))
        ;; Let insertion types place what is typed at a shared position: text typed at the column lands between
        ;; `:mid-beg' and `:mid-end', at the line end after `:orig-end'
        (setq evil-block-ghost--template
              (list :mid-beg (copy-marker pt) :mid-end (copy-marker pt t)
                    :orig-end (and (< pt lend) (copy-marker lend))
                    :end (copy-marker lend t) :lines lines :col col :ghosts ghosts
                    :shown (cons "" ""))))
      (add-hook 'post-command-hook #'evil-block-ghost--preview nil t)
      (add-hook 'evil-insert-state-exit-hook #'evil-block-ghost--apply nil t)
      (evil-insert-state 1))))

(defun evil-block-ghost--preview ()
  (when-let* ((tpl evil-block-ghost--template))
    (cl-destructuring-bind (&key mid-beg mid-end orig-end end ghosts shown &allow-other-keys) tpl
      (let ((mid (buffer-substring-no-properties mid-beg mid-end))
            (suffix (if orig-end (buffer-substring-no-properties orig-end end) "")))
        ;; Skip the overlays when only point moved: touching them redisplays them
        (unless (and (equal mid (car shown)) (equal suffix (cdr shown)))
          (setcar shown mid)
          (setcdr shown suffix)
          (let ((mid (propertize mid 'face 'evil-block-ghost))
                (suffix (propertize suffix 'face 'evil-block-ghost)))
            (dolist (ov ghosts)
              (overlay-put ov 'before-string mid)
              (overlay-put ov 'after-string suffix))))))))

;; Apply before insert state ends its undo step, so the whole edit is one undo
(defun evil-block-ghost--apply ()
  (remove-hook 'evil-insert-state-exit-hook #'evil-block-ghost--apply t)
  (remove-hook 'post-command-hook #'evil-block-ghost--preview t)
  (when-let* ((tpl (prog1 evil-block-ghost--template (setq evil-block-ghost--template nil))))
    (mapc #'delete-overlay (plist-get tpl :ghosts))
    (cl-destructuring-bind (&key mid-beg mid-end orig-end end lines col &allow-other-keys) tpl
      (let ((mid (buffer-substring-no-properties mid-beg mid-end))
            (suffix (if orig-end (buffer-substring-no-properties orig-end end) ""))
            starts)
        (save-excursion
          (goto-char end)
          (dotimes (_ lines)
            (forward-line 1)
            (push (point-marker) starts))
          (setq starts (nreverse starts))
          (when starts
            (combine-change-calls (car starts) (line-end-position)
              (dolist (start starts)
                (goto-char start)
                (move-to-column col)
                (insert mid)
                (end-of-line)
                (insert suffix)))))
        (dolist (m (append starts (list mid-beg mid-end orig-end end)))
          (when m (set-marker m nil)))))))

(provide 'evil-block-ghost)

;;; evil-block-ghost.el ends here
