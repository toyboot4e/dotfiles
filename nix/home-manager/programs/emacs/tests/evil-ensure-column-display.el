;;; evil-ensure-column-display.el --- Check the column of the evil patch on images -*- lexical-binding: t -*-

;; emacs --batch -l evil-ensure-column-display.el
;;
;; Moves from column 6 of a text line onto a line whose characters each show one row of an
;; image, as kitty-graphics draws one in a terminal, and fails when `evil-ensure-column' then
;; moves point to column 6 of that line, which shows another row. On text lines it keeps the
;; column.

(require 'evil)

(defvar toy/test-failures 0)

(with-temp-buffer
  (insert "plain text line\n[[./image.png]]\nanother text line\n")
  (let ((image (save-excursion (goto-char (point-min)) (forward-line 1) (point)))
        (evil-start-of-line nil)
        (last-command nil))
    (dotimes (row 4)
      ;; Two cells a row, so column 6 is on row 3
      (overlay-put (make-overlay (+ image row) (+ image row 1)) 'display "xx\n"))
    (goto-char (point-min))
    (move-to-column 6)
    (evil-ensure-column (goto-char (+ image 1)))
    (unless (= (point) (+ image 1))
      (setq toy/test-failures (1+ toy/test-failures))
      (message "FAIL point left row 1 of the image for row %d" (- (point) image)))
    (goto-char (point-min))
    (move-to-column 6)
    (evil-ensure-column (forward-line 2))
    (unless (= (current-column) 6)
      (setq toy/test-failures (1+ toy/test-failures))
      (message "FAIL a text line got column %d, not 6" (current-column)))))

(kill-emacs (if (zerop toy/test-failures) 0 1))
