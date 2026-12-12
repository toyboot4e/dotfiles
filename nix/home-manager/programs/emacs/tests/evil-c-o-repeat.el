;;; evil-c-o-repeat.el --- Check the C-o repeat of the evil patch -*- lexical-binding: t -*-

;; emacs --batch -l evil-c-o-repeat.el
;;
;; Types an insertion that uses C-o on the first line, `.' on the second, and fails when the
;; two lines differ or `u' doesn't undo the whole insertion.

(require 'evil)
(evil-mode 1)
(fset 'evil-echo #'ignore)

(defvar toy/test-failures 0)

(defconst toy/test-line "aa bb cc z")

(defun toy/test-keys (keys)
  "Run KEYS on three copies of `toy/test-line' and return the buffer text."
  (with-current-buffer (get-buffer-create "*evil-c-o-repeat*")
    (switch-to-buffer (current-buffer))
    (evil-normal-state)
    (let ((inhibit-read-only t)) (erase-buffer))
    (buffer-disable-undo)
    (buffer-enable-undo)
    (setq evil-repeat-ring (make-ring 10))
    (dotimes (_ 3) (insert toy/test-line "\n"))
    (goto-char (point-min))
    (condition-case err
        (progn (execute-kbd-macro (kbd keys)) (buffer-string))
      (error (format "%S" err)))))

(defun toy/test-repeat (insertion &optional setup)
  "Fail unless `.' repeats INSERTION, typed after SETUP, the same way."
  (let* ((setup (if setup (concat setup " ") ""))
         (typed (toy/test-keys (format "%s%s <escape> j0 %s <escape>" setup insertion insertion)))
         (repeated (toy/test-keys (format "%s%s <escape> j0 ." setup insertion)))
         (undone (toy/test-keys (format "%s%s <escape> u" setup insertion))))
    (unless (equal typed repeated)
      (setq toy/test-failures (1+ toy/test-failures))
      (message "FAIL %s\n  typed:    %S\n  repeated: %S" insertion typed repeated))
    (unless (or setup (equal undone (toy/test-keys "")))
      (setq toy/test-failures (1+ toy/test-failures))
      (message "FAIL u after %s: %S" insertion undone))))

(dolist (insertion '("ifoo C-o dw bar" "ifoo C-o 2dw bar" "ifoo C-o diw C-o 2x bar"
                     "ifoo C-o w bar" "ifoo C-o 2w bar" "ifoo C-o $ bar" "ifoo C-o fz bar"
                     "ifoo C-o tz bar" "ifoo C-o /c RET bar" "ifoo C-o ~ bar" "ifoo C-o gUiw bar"
                     "ifoo C-o ra bar" "ifoo C-o zz bar" "ifoo C-o yy bar" "ifoo C-o dw"
                     "A C-o dw bar" "cwfoo C-o dw bar" "Rfoo C-o dw bar"))
  (toy/test-repeat insertion))
(toy/test-repeat "ifoo C-o 3p bar" "yiw")

;; Not repeatable: the insertion around them still is
(dolist (keys '("ifoo C-o u bar <escape> j0 ." "ifoo C-o :s/a/A/ RET bar <escape> j0 ."))
  (let ((text (toy/test-keys keys)))
    (unless (string-match-p "\nfoobaraa bb cc z\n" text)
      (setq toy/test-failures (1+ toy/test-failures))
      (message "FAIL %s: %S" keys text))))

(let ((text (toy/test-keys "ifoo C-o dw bar <escape> j0 3.")))
  (unless (string-match-p "\nfoobarbb cc z\n" text)
    (setq toy/test-failures (1+ toy/test-failures))
    (message "FAIL count of . went to C-o's command: %S" text)))

(kill-emacs (if (zerop toy/test-failures) 0 1))
