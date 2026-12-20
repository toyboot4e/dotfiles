;;; magit-log-lanes.el --- Draw Magit's log graph as lazygit does -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.0"))
;; Keywords: vc, tools
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; `magit-log-lanes-mode' draws the graph of Magit's logs with Unicode, as lazygit does: commits as
;; `magit-log-lanes-node', merges as `magit-log-lanes-merge', and lanes that bend with box-drawing characters. The graph
;; is laid out from the parents of each commit rather than taken from git, whose rows that only shift lanes go.

;;; Code:

(require 'cl-lib)
(require 'magit-log)

(defgroup magit-log-lanes nil
  "Draw Magit's log graph as lazygit does."
  :group 'magit-extensions)

(defcustom magit-log-lanes-node "◯"
  "The glyph of a commit."
  :type 'string)

(defcustom magit-log-lanes-merge "⏣"
  "The glyph of a merge."
  :type 'string)

;; Box-drawing glyph by the sides a cell connects: up 1, down 2, left 4, right 8
(defconst magit-log-lanes--graph-box " │││─╯╮┤─╰╭├─┴┬┼")

;; While a graph log is inserted: t, or `first-parent'; nil once its output is redrawn
(defvar magit-log-lanes--graph nil)

(defun magit-log-lanes--insert-log (fn keep-error revs &optional args files)
  "Call FN with KEEP-ERROR, REVS, ARGS and FILES, asking git for parents when ARGS draw a graph."
  (if (and (member "--graph" args) (not (member "--reverse" args)))
      (let ((magit-log-heading-format
             (string-replace "--format=" "--format=%%x1e%%H %%P%%x1e" magit-log-heading-format))
            (magit-log-lanes--graph (if (member "--first-parent" args) 'first-parent t)))
        (funcall fn keep-error revs args files))
    (funcall fn keep-error revs args files)))

(defun magit-log-lanes--graph-string (bits &optional node glyph)
  "The graph of a row from the sides each cell connects, with GLYPH at slot NODE."
  (let ((chars (make-vector (length bits) nil)))
    (dotimes (col (length bits))
      (aset chars col (aref magit-log-lanes--graph-box (aref bits col))))
    (when node
      (aset chars (* 2 node) (string-to-char glyph)))
    (string-trim-right (concat chars) " +")))

(defun magit-log-lanes--draw-graph (first-parent)
  "Replace git's graph after point with one laid out from parents, as lazygit does.
Git's rows that only shift lanes go; each remaining graph becomes spaces, which the washer's regexps match, with its
glyphs in the `magit-log-lanes' property."
  (let ((pipes nil)                   ; Lanes leaving the last row: (slot . hash), by slot
        (lanes "")                    ; Their graph on a row without a commit
        rows)
    (while (not (eobp))
      (cond
       ((looking-at "\\([-_/|\\*o<>. ]*\\)\x1e\\([0-9a-f]+\\) ?\\([0-9a-f ]*\\)\x1e")
        (let* ((bol (point))
               (len (- (match-end 1) bol))
               (seg (list (match-end 1) (match-end 0)))
               (run (match-string-no-properties 1))
               (hash (match-string-no-properties 2))
               (parents (split-string (match-string-no-properties 3) " " t))
               ;; `--left-right' marks the node with its side
               (side (cond ((string-search "<" run) "<") ((string-search ">" run) ">")))
               (parents (if first-parent (seq-take parents 1) parents))
               (pos (or (car (rassoc hash pipes))
                        (if pipes (1+ (car (car (last pipes)))) 0)))
               (ends (cl-loop for (slot . h) in pipes
                              when (and (equal h hash) (/= slot pos)) collect slot))
               (continuing (seq-remove (lambda (p) (equal (cdr p) hash)) pipes))
               (n (+ 2 (length parents) (max pos (if pipes (car (car (last pipes))) 0))))
               (bits (make-vector (* 2 n) 0))
               ;; Slots that a horizontal line crosses, or that a lane leaves the row on
               (blocked (make-bool-vector n nil))
               (taken (make-bool-vector n nil))
               ;; Lanes that a parent joins on this row, which stay put
               (pinned nil)
               next)
          (cl-labels ((add (slot b) (aset bits (* 2 slot) (logior (aref bits (* 2 slot)) b)))
                      (span (a b)
                        (let ((lo (min a b)) (hi (max a b)))
                          (add lo 8)
                          (cl-loop for col from (1+ (* 2 lo)) below (* 2 hi)
                                   do (aset bits col (logior (aref bits col) 12)))
                          (add hi 4)
                          (cl-loop for i from lo to hi do (aset blocked i t)))))
            (apply #'delete-region seg)
            (aset blocked pos t)
            (aset taken pos t)
            (dolist (slot ends)
              (add slot 1)
              (span slot pos))
            ;; A merge's other parent joins a lane that leads to it with no lane between, or takes the leftmost slot
            ;; that no lane holds, or an ending lane's slot
            (cl-loop
             for p in parents
             for first = t then nil
             for k = (and (not first)
                          (let ((k (car (rassoc p continuing))))
                            (and k (cl-loop for i from (1+ (min pos k)) below (max pos k)
                                            never (or (assq i continuing) (assq i next)))
                                 k)))
             do (cond
                 (k (push k pinned)
                    (span pos k))
                 (first (push (cons pos p) next))
                 (t (let ((j 0))
                      (while (or (aref taken j) (assq j continuing)
                                 (and (aref blocked j) (not (memq j ends))))
                        (setq j (1+ j)))
                      (push (cons j p) next)
                      (aset taken j t)
                      (add j 2)
                      (span pos j)))))
            ;; Other lanes go on, shifting left over the slots that nothing crosses, and joining the lane on their left
            ;; when it leads to the same commit
            (pcase-dolist (`(,slot . ,h) continuing)
              (let ((s slot))
                (unless (memq slot pinned)
                  (while (and (> s 0) (not (aref blocked (1- s))) (not (aref taken (1- s))))
                    (setq s (1- s))))
                (let ((left (and (> s 0) (not (memq slot pinned))
                                 (not (aref blocked (1- s))) (assq (1- s) next))))
                  (cond
                   ((equal (cdr left) h)
                    (add slot 1)
                    (span (1- s) slot))
                   ((= s slot)
                    (push (cons s h) next)
                    (aset taken s t)
                    (add slot 3))
                   (t
                    (push (cons s h) next)
                    (aset taken s t)
                    (add slot 1)
                    (add s 2)
                    (span s slot))))))
            (setq pipes (sort next (lambda (a b) (< (car a) (car b)))))
            (setq lanes nil)
            (push (list bol len (magit-log-lanes--graph-string
                                 bits pos (cond (side)
                                                ((cdr parents) magit-log-lanes-merge)
                                                (t magit-log-lanes-node))))
                  rows))))
       ((looking-at "[|/\\_ ]*[/\\_][|/\\_ ]*$")
        (push (list (point)) rows))
       (t
        (looking-at "\\(?:\\(?:[| ] \\)*|\\(?: \\|$\\)\\)?")
        (unless lanes
          (let ((bits (make-vector (if pipes (+ 2 (* 2 (car (car (last pipes))))) 0) 0)))
            (pcase-dolist (`(,slot . ,_) pipes) (aset bits (* 2 slot) 3))
            (setq lanes (magit-log-lanes--graph-string bits))))
        (push (list (point) (- (match-end 0) (point)) lanes) rows)))
      (forward-line))
    (pcase-dolist (`(,bol ,len ,graph) rows)
      (goto-char bol)
      (if (not len)
          (delete-region bol (pos-bol 2))
        (delete-region bol (+ bol len))
        (unless (string-empty-p graph)
          (insert (propertize (make-string (1+ (length graph)) ?\s)
                              'magit-log-lanes (concat graph " "))))))))

(defun magit-log-lanes--wash-rev (&rest _)
  (when magit-log-lanes--graph
    (let ((first-parent (eq magit-log-lanes--graph 'first-parent)))
      (setq magit-log-lanes--graph nil)
      (save-excursion (magit-log-lanes--draw-graph first-parent)))))

(defun magit-log-lanes--wash-log (&rest _)
  (save-excursion
    (let ((pos (point-min)))
      (while (setq pos (text-property-not-all pos (point-max) 'magit-log-lanes nil))
        (let ((graph (get-text-property pos 'magit-log-lanes))
              (end (next-single-property-change pos 'magit-log-lanes nil (point-max)))
              (props (copy-sequence (text-properties-at pos))))
          (cl-remf props 'magit-log-lanes)
          (goto-char end)
          (insert (apply #'propertize graph props))
          (delete-region pos end)
          (setq pos (+ pos (length graph))))))))

;;;###autoload
(define-minor-mode magit-log-lanes-mode
  "Draw the graph of Magit's logs with Unicode, as lazygit does."
  :global t
  :group 'magit-log-lanes
  (if magit-log-lanes-mode
      (progn
        (advice-add 'magit--insert-log :around #'magit-log-lanes--insert-log)
        (advice-add 'magit-log-wash-rev :before #'magit-log-lanes--wash-rev)
        (advice-add 'magit-log-wash-log :after #'magit-log-lanes--wash-log))
    (advice-remove 'magit--insert-log #'magit-log-lanes--insert-log)
    (advice-remove 'magit-log-wash-rev #'magit-log-lanes--wash-rev)
    (advice-remove 'magit-log-wash-log #'magit-log-lanes--wash-log)))

(provide 'magit-log-lanes)

;;; magit-log-lanes.el ends here
