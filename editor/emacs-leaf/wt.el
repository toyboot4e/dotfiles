;;; wt.el --- Sidebar and picker of git worktrees -*- lexical-binding: t -*-

;;; Commentary:

;; The Emacs side of bin/wt, for working on many worktrees in one Emacs.  Each worktree gets a tab of `tab-bar-mode'.
;;
;; `wt-sidebar' lists the projects with open buffers, with all the worktrees of the current one.  `wt-dashboard' picks
;; among those and the repositories of ghq.  `wt-claude' runs Claude Code in the worktree with ghostel.
;;
;; Agent marks come from tool/claude/hooks/tmux-agent.sh, for Claude in the panes of tmux and in our own terminals.
;; Pull requests and changes come from the cache of the tmux picker (bin/wt/pick.ts).

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'tab-bar)

(declare-function consult--buffer-preview "consult")
(declare-function consult--read "consult")
(declare-function evil-define-key* "evil-core")
(declare-function evil-set-initial-state "evil-core")
(declare-function ghostel-exec "ghostel")
(declare-function magit-status-setup-buffer "magit-status")

(defgroup wt nil
  "Sidebar and picker of git worktrees."
  :group 'tools)

(defcustom wt-sidebar-width 30
  "Columns of the sidebar."
  :type 'natnum)

(defcustom wt-open-function #'magit-status-setup-buffer
  "Function that shows a worktree without buffers yet, called with its directory."
  :type 'function)

(defcustom wt-poll-seconds 2
  "Seconds between looks at the agents while a sidebar shows."
  :type 'number)

(defvar wt-picker (expand-file-name "../../bin/wt/pick.ts" (file-truename (or load-file-name buffer-file-name "")))
  "The script that saves the pull requests and changes.")

(defface wt-project '((t :inherit bold)) "Main checkouts.")
(defface wt-idle '((t :inherit shadow)) "Worktrees without buffers.")
(defface wt-current '((((background light)) :background "#c8f0dc" :extend t) (t :background "#1e4a36" :extend t))
  "The worktree of the current window.")
(defface wt-busy '((t :foreground "#9b86d9")) "Working agents.")
(defface wt-done '((t :foreground "#1fb5a8" :weight bold)) "Finished agents.")
(defface wt-wait '((t :foreground "#d9534f" :weight bold)) "Waiting agents.")

;;; Worktrees

(cl-defstruct (wt-tree (:constructor wt-tree-make)) path branch main)

(defun wt--read (file)
  "The trimmed contents of FILE, or nil."
  (when (file-regular-p file)
    (with-temp-buffer
      (insert-file-contents-literally file)
      (string-trim (buffer-string)))))

(defun wt--branch (git-dir)
  "The branch checked out in GIT-DIR, or nil."
  (when-let* ((head (wt--read (expand-file-name "HEAD" git-dir)))
              ((string-prefix-p "ref: refs/heads/" head)))
    (substring head (length "ref: refs/heads/"))))

(defvar wt--repo-cache (make-hash-table :test #'equal)
  "Directory to (MAIN . GIT-DIR), or `none'.")

(defun wt--repo (dir)
  "The (MAIN . GIT-DIR) of the repository holding DIR, or nil."
  (let ((known (gethash dir wt--repo-cache)))
    (unless known
      (setq known
            (or (when-let* ((root (locate-dominating-file dir ".git"))
                            (dot-git (expand-file-name ".git" root)))
                  (if (file-directory-p dot-git)
                      (cons (directory-file-name (expand-file-name root)) dot-git)
                    (when-let* ((link (wt--read dot-git))
                                ((string-prefix-p "gitdir: " link))
                                (own (expand-file-name (substring link 8) root)))
                      (if-let* ((common (wt--read (expand-file-name "commondir" own)))
                                (git (directory-file-name (expand-file-name common own))))
                          (cons (directory-file-name (file-name-directory git)) git)
                        ;; A submodule
                        (cons (directory-file-name (expand-file-name root)) own)))))
                'none))
      (puthash dir known wt--repo-cache))
    (and (consp known) known)))

(defun wt--worktrees (repo)
  "The worktrees of REPO as `wt--repo' returns it, the main checkout first."
  (pcase-let* ((`(,main . ,git) repo)
               (dir (expand-file-name "worktrees" git)))
    (cons (wt-tree-make :path main :branch (wt--branch git) :main main)
          (when (file-directory-p dir)
            (sort (delq nil
                        (mapcar (lambda (own)
                                  (when-let* ((link (wt--read (expand-file-name "gitdir" own)))
                                              (dot-git (expand-file-name link own))
                                              ((file-exists-p dot-git)))
                                    (wt-tree-make :path (directory-file-name (file-name-directory dot-git))
                                                  :branch (wt--branch own) :main main)))
                                (directory-files dir t directory-files-no-dot-files-regexp t)))
                  (lambda (a b) (string< (wt-tree-path a) (wt-tree-path b))))))))

(defun wt--root (dir)
  "The root of the worktree holding DIR, or nil."
  (unless (file-remote-p dir)
    (when-let* ((root (locate-dominating-file dir ".git")))
      (directory-file-name (expand-file-name root)))))

(defun wt--label (tree)
  "The name of TREE within its project."
  (let ((ws (concat (wt-tree-main tree) "-ws/"))
        (path (wt-tree-path tree)))
    (if (string-prefix-p ws path)
        (substring path (length ws))
      (file-name-nondirectory path))))

(defun wt--project (tree)
  "The name of the project of TREE."
  (file-name-nondirectory (wt-tree-main tree)))

(defvar-local wt--buffer-root nil
  "(DIRECTORY . ROOT) of the buffer, while its directory stays.")

(defun wt--root-of-buffer (buffer)
  "The worktree root of BUFFER, or nil if it belongs to none or is internal."
  (with-current-buffer buffer
    (unless (or (string-prefix-p " " (buffer-name)) (eq major-mode 'wt-sidebar-mode))
      (unless (equal (car wt--buffer-root) default-directory)
        (setq wt--buffer-root (cons default-directory (wt--root default-directory))))
      (cdr wt--buffer-root))))

(defun wt--buffers ()
  "Hash table of worktree roots to their buffers, the last used first."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (buffer (buffer-list))
      (when-let* ((root (wt--root-of-buffer buffer)))
        (push buffer (gethash root table))))
    (maphash (lambda (root buffers) (puthash root (nreverse buffers) table)) table)
    table))

(defun wt--current-root ()
  "The worktree of the selected window, or of the last one used if that is the sidebar."
  (let ((window (selected-window)))
    (when (eq (buffer-local-value 'major-mode (window-buffer window)) 'wt-sidebar-mode)
      (setq window (or (get-mru-window nil t t) window)))
    (wt--root-of-buffer (window-buffer window))))

;;; Agents

(defvar wt--tmux-agents nil "List of (DIRECTORY . STATE) of the panes of tmux.")
(defvar wt--agents-dir (expand-file-name (format "wt-agents-%d/" (emacs-pid)) temporary-file-directory)
  "Where the hooks of our own agents write their states.")
(defvar-local wt-agent-file nil "The state file of the agent in this terminal.")

(defun wt--agents ()
  "Hash table of worktree roots to the states of their agents."
  (let ((table (make-hash-table :test #'equal)))
    (pcase-dolist (`(,dir . ,state) wt--tmux-agents)
      (when-let* (((file-directory-p dir)) (root (wt--root dir)))
        (push state (gethash root table))))
    (dolist (buffer (buffer-list))
      (when-let* ((file (buffer-local-value 'wt-agent-file buffer))
                  (state (wt--read file))
                  ((member state '("busy" "done" "wait")))
                  (root (wt--root-of-buffer buffer)))
        ;; Seen
        (if (and (not (equal state "busy")) (eq buffer (window-buffer (selected-window))))
            (delete-file file)
          (push state (gethash root table)))))
    table))

(defvar wt--poll nil "The running look at tmux.")

(defun wt--poll-tmux (then)
  "Look up the agents in tmux without blocking, and call THEN if they changed."
  (unless (process-live-p wt--poll)
    (let ((output ""))
      (setq wt--poll
            (ignore-errors
              (make-process
               :name "wt-agents" :noquery t :connection-type 'pipe
               :command '("tmux" "-u" "list-panes" "-a" "-F" "#{@agent}\t#{pane_current_path}")
               :filter (lambda (_ text) (setq output (concat output text)))
               :sentinel
               (lambda (process _)
                 (unless (process-live-p process)
                   (let ((agents (seq-keep (lambda (line)
                                             (pcase (split-string line "\t")
                                               (`(,(and state (or "busy" "done" "wait")) ,dir) (cons dir state))))
                                           (split-string output "\n" t))))
                     (unless (equal agents wt--tmux-agents)
                       (setq wt--tmux-agents agents)
                       (funcall then)))))))))))

(defun wt--marks (states)
  "The marks of STATES, as the tabs of tmux draw them."
  (mapconcat (pcase-lambda (`(,state ,mark ,face))
               (propertize (string-join (make-list (seq-count (lambda (s) (equal s state)) states) mark)) 'face face))
             '(("busy" "●" wt-busy) ("done" "✓" wt-done) ("wait" "!" wt-wait))))

;;;###autoload
(defun wt-claude ()
  "Show Claude Code of the current worktree in a terminal, starting it if there is none."
  (interactive)
  (require 'ghostel)
  (let* ((root (or (wt--current-root) (user-error "Not in a git repository")))
         (name (format "*claude %s*" (wt--tab-name (wt--tree-at root))))
         (buffer (get-buffer name)))
    (if (and buffer (process-live-p (get-buffer-process buffer)))
        (pop-to-buffer buffer)
      (make-directory wt--agents-dir t)
      (let* ((file (make-temp-name (expand-file-name "agent-" wt--agents-dir)))
             (default-directory (file-name-as-directory root))
             ;; The hooks would mark the pane of this Emacs
             (process-environment (append (list (concat "WT_AGENT_FILE=" file) "TMUX" "TMUX_PANE")
                                          process-environment)))
        (when buffer (kill-buffer buffer))
        (setq buffer (get-buffer-create name))
        (with-current-buffer buffer (setq default-directory (file-name-as-directory root)))
        (pop-to-buffer buffer)
        (ghostel-exec buffer "claude")
        (with-current-buffer buffer (setq wt-agent-file file))))))

;;; Tabs

(defun wt--tree-at (root)
  "The worktree at ROOT."
  (seq-find (lambda (tree) (equal (wt-tree-path tree) root)) (wt--worktrees (wt--repo root))))

(defun wt--tab-name (tree)
  "The name of the tab of TREE."
  (let ((project (wt--project tree)) (label (wt--label tree)))
    (if (equal project label) project (format "%s:%s" project label))))

(defun wt-switch (root)
  "Go to the tab of the worktree at ROOT, or open one."
  (let* ((tree (or (wt--tree-at root) (user-error "No worktree at %s" root)))
         (name (wt--tab-name tree))
         (tabs (funcall tab-bar-tabs-function))
         (index (seq-position tabs name (lambda (tab name) (equal (alist-get 'name (cdr tab)) name))))
         (sidebar (wt--sidebar-window))
         (from (wt--current-root)))
    (cond (index (tab-bar-select-tab (1+ index)))
          ((equal from root) (tab-bar-rename-tab name))
          (t
           ;; Name the tab left behind too, so that it is found again
           (when-let* ((from) (tree (wt--tree-at from))
                       ((not (alist-get 'explicit-name (cdr (assq 'current-tab tabs))))))
             (tab-bar-rename-tab (wt--tab-name tree)))
           (let ((tab-bar-new-tab-choice t)) (tab-bar-new-tab))
           (tab-bar-rename-tab name)
           (when-let* ((copy (wt--sidebar-window))) (delete-window copy))
           (delete-other-windows)
           (if-let* ((buffer (car (gethash root (wt--buffers)))))
               (switch-to-buffer buffer nil t)
             (let ((default-directory (file-name-as-directory root))
                   (display-buffer-overriding-action '((display-buffer-same-window))))
               (funcall wt-open-function default-directory)))))
    (when (and sidebar (not (wt--sidebar-window)))
      (wt--sidebar-show))))

;;; Sidebar

(defvar-keymap wt-sidebar-mode-map
  :parent special-mode-map
  "RET" #'wt-sidebar-go
  "<mouse-1>" #'wt-sidebar-click
  "n" #'next-line
  "p" #'previous-line
  "h" #'wt-sidebar-previous-project
  "l" #'wt-sidebar-next-project
  "c" #'wt-sidebar-claude
  "q" #'wt-sidebar-leave
  "g" #'wt-sidebar-refresh)

(define-derived-mode wt-sidebar-mode special-mode "Worktrees"
  "Major mode of the sidebar of worktrees."
  (setq-local truncate-lines t
              mode-line-format nil
              header-line-format nil
              tab-line-format nil
              tab-line-exclude t
              window-size-fixed 'width)
  (setq-local show-trailing-whitespace nil
              global-hl-line-mode nil
              ;; Font lock would take away the faces of the rows
              font-lock-unfontify-region-function #'ignore)
  (display-line-numbers-mode -1))

(with-eval-after-load 'evil
  (evil-set-initial-state 'wt-sidebar-mode 'normal)
  (evil-define-key* 'normal wt-sidebar-mode-map
    (kbd "RET") #'wt-sidebar-go
    [mouse-1] #'wt-sidebar-click
    "h" #'wt-sidebar-previous-project
    "l" #'wt-sidebar-next-project
    "c" #'wt-sidebar-claude
    "q" #'wt-sidebar-leave
    (kbd "<escape>") #'wt-sidebar-leave
    "gr" #'wt-sidebar-refresh))

(defconst wt--sidebar-name "@worktrees")

(defun wt--sidebar-window ()
  "The window of the sidebar on this frame, or nil."
  (when-let* ((buffer (get-buffer wt--sidebar-name)))
    (get-buffer-window buffer)))

(defun wt--projects (buffers)
  "Lists of worktrees of the repositories with BUFFERS, by name."
  (let (repos)
    (maphash (lambda (root _) (when-let* ((repo (wt--repo root))) (cl-pushnew repo repos :test #'equal))) buffers)
    (sort (mapcar #'wt--worktrees repos)
          (lambda (a b) (string-lessp (wt--project (car a)) (wt--project (car b)))))))

(defun wt--sort (trees buffers agents)
  "TREES with the main checkout first, then those with BUFFERS or AGENTS."
  (let ((open (lambda (tree) (let ((path (wt-tree-path tree))) (or (gethash path buffers) (gethash path agents))))))
    (cons (car trees) (append (seq-filter open (cdr trees)) (seq-remove open (cdr trees))))))

(defun wt--insert-row (tree indent buffers agents current)
  "Insert the row of TREE after INDENT columns, given BUFFERS, AGENTS and the CURRENT root."
  (let* ((path (wt-tree-path tree))
         (marks (wt--marks (gethash path agents)))
         (room (- wt-sidebar-width 3 indent (length marks)))
         (name (truncate-string-to-width (wt--label tree) room nil ?\s "…"))
         (start (point)))
    (insert (make-string (1+ indent) ?\s)
            (propertize name 'face (cond ((not (or (gethash path buffers) (gethash path agents))) 'wt-idle)
                                         ((zerop indent) 'wt-project)))
            marks "\n")
    (add-text-properties start (point) (list 'wt-root path 'mouse-face 'highlight))
    (when (equal path current)
      (add-face-text-property start (point) 'wt-current t))))

(defvar wt--drawn nil "What the sidebar shows, to redraw it only when that changes.")

(defun wt--sidebar-draw (&optional force)
  "Draw the sidebar if it shows and anything changed, or with FORCE."
  (when-let* ((window (wt--sidebar-window)))
    (let* ((buffers (wt--buffers))
           (agents (wt--agents))
           (current (wt--current-root))
           (projects (wt--projects buffers))
           (state (list current projects (sort (hash-table-keys buffers) #'string<)
                        (let (all) (maphash (lambda (k v) (push (cons k v) all)) agents) all))))
      (unless (and (not force) (equal state wt--drawn))
        (setq wt--drawn state)
        (with-current-buffer (window-buffer window)
          (let* ((inhibit-read-only t)
                 (at (or (get-text-property (window-point window) 'wt-root) current))
                 (previous-large nil)
                 (first t))
            (erase-buffer)
            (dolist (trees projects)
              (let* ((expanded (seq-some (lambda (tree) (equal (wt-tree-path tree) current)) trees))
                     (sorted (wt--sort trees buffers agents))
                     (shown (cons (car sorted)
                                  (seq-filter (lambda (tree)
                                                (let ((path (wt-tree-path tree)))
                                                  (or expanded (gethash path buffers) (gethash path agents))))
                                              (cdr sorted))))
                     (large (cdr shown)))
                (when (and (not first) (or large previous-large)) (insert "\n"))
                (setq first nil previous-large large)
                (wt--insert-row (car shown) 0 buffers agents current)
                (dolist (tree (cdr shown)) (wt--insert-row tree 1 buffers agents current))))
            (wt--sidebar-goto at window)))))))

(defun wt--sidebar-goto (root window)
  "Move to the row of ROOT in WINDOW of the sidebar."
  (goto-char (point-min))
  (let ((match (text-property-search-forward 'wt-root root #'equal)))
    (goto-char (if match (prop-match-beginning match) (point-min)))
    (set-window-point window (point))))

(defvar wt--timer nil)

(defun wt--tick ()
  "Look for changes while a sidebar shows, and stop once none does."
  (if (get-buffer-window wt--sidebar-name t)
      (progn (wt--sidebar-draw)
             (wt--poll-tmux #'wt--sidebar-draw))
    (when wt--timer (cancel-timer wt--timer))
    (setq wt--timer nil)))

(defvar wt--soon nil)

(defun wt--sidebar-soon (&rest _)
  "Draw the sidebar once the current command is over."
  (when (and (not wt--soon) (wt--sidebar-window))
    (setq wt--soon (run-at-time 0 nil (lambda () (setq wt--soon nil) (wt--sidebar-draw))))))

(defun wt--sidebar-show ()
  "Show the sidebar at the right of the frame, without selecting it."
  (let* ((buffer (get-buffer-create wt--sidebar-name))
         (window (progn
                   (with-current-buffer buffer (unless (derived-mode-p 'wt-sidebar-mode) (wt-sidebar-mode)))
                   (display-buffer-in-side-window
                    buffer `((side . right) (window-width . ,wt-sidebar-width)
                             (window-parameters (no-delete-other-windows . t) (no-other-window . nil)))))))
    (set-window-dedicated-p window t)
    (add-hook 'window-selection-change-functions #'wt--sidebar-soon)
    (add-hook 'window-buffer-change-functions #'wt--sidebar-soon)
    (wt--sidebar-draw t)
    (unless wt--timer (setq wt--timer (run-at-time 0 wt-poll-seconds #'wt--tick)))
    window))

;;;###autoload
(defun wt-sidebar ()
  "Toggle the sidebar of worktrees."
  (interactive)
  (if-let* ((window (wt--sidebar-window)))
      (delete-window window)
    (wt--sidebar-show)))

;;;###autoload
(defun wt-sidebar-focus ()
  "Select the sidebar of worktrees, showing it first if needed."
  (interactive)
  (select-window (or (wt--sidebar-window) (wt--sidebar-show)))
  (wt--sidebar-goto (wt--current-root) (selected-window)))

(defun wt-sidebar-refresh ()
  "Look for new worktrees and agents."
  (interactive)
  (clrhash wt--repo-cache)
  (wt--poll-tmux #'wt--sidebar-draw)
  (wt--sidebar-draw t))

(defun wt-sidebar-leave ()
  "Go back to the window used before the sidebar."
  (interactive)
  (when-let* ((window (get-mru-window nil t t))) (select-window window)))

(defun wt--row ()
  "The worktree root of the row at point."
  (or (get-text-property (pos-bol) 'wt-root) (user-error "No worktree here")))

(defun wt-sidebar-go ()
  "Go to the worktree at point and stay in the sidebar.  On the current one, enter it."
  (interactive)
  (let ((root (wt--row)) (from (wt--current-root)))
    (wt-sidebar-leave)
    (unless (equal root from)
      (wt-switch root)
      (wt-sidebar-focus))))

(defun wt-sidebar-click (event)
  "Go to the worktree of the row clicked by EVENT."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (goto-char (posn-point (event-start event)))
  (let ((root (wt--row)))
    (wt-sidebar-leave)
    (wt-switch root)))

(defun wt-sidebar-claude ()
  "Go to the worktree at point and show its Claude Code."
  (interactive)
  (let ((root (wt--row)))
    (wt-sidebar-leave)
    (wt-switch root)
    (wt-claude)))

(defun wt-sidebar-next-project (&optional step)
  "Move to the next project, or by STEP."
  (interactive)
  (let* ((step (or step 1))
         (project (lambda () (when-let* ((root (get-text-property (pos-bol) 'wt-root))) (car (wt--repo root)))))
         (from (funcall project))
         (start (point)))
    (while (and (zerop (forward-line step)) (not (eobp))
                (member (funcall project) (list nil from))))
    (if (member (funcall project) (list nil from))
        (goto-char start)
      ;; To the first row of the project
      (let ((to (funcall project)))
        (while (and (not (bobp)) (save-excursion (forward-line -1) (equal (funcall project) to)))
          (forward-line -1))))))

(defun wt-sidebar-previous-project ()
  "Move to the previous project."
  (interactive)
  (wt-sidebar-next-project -1))

;;; Dashboard

(defun wt--cache (name)
  "The cache file NAME of the tmux picker as a hash table, or an empty one."
  (let ((file (expand-file-name name (or (getenv "XDG_CACHE_HOME") "~/.cache"))))
    (or (ignore-errors
          (with-temp-buffer
            (insert-file-contents file)
            (json-parse-buffer :null-object nil :false-object nil :array-type 'list)))
        (make-hash-table :test #'equal))))

(defun wt--draw-pr (pr branch)
  "The number and state of PR, if it is of BRANCH."
  (if (not (and pr branch (equal (gethash "branch" pr) branch)))
      ""
    (let ((number (propertize (format "#%d" (gethash "number" pr)) 'face 'shadow)))
      (pcase (gethash "state" pr)
        ("MERGED" (concat number " " (propertize "merged" 'face 'wt-busy)))
        ("CLOSED" (concat number " " (propertize "closed" 'face 'shadow)))
        (_ (concat number
                   (pcase (gethash "ci" pr)
                     ("pass" (propertize " ✓" 'face 'success))
                     ("fail" (propertize " ✗" 'face 'error))
                     ("pending" (propertize " ●" 'face 'warning)))
                   (when (gethash "draft" pr) (propertize " draft" 'face 'shadow))))))))

(defun wt--draw-changes (details)
  "The numbers of lines added and removed in DETAILS."
  (let ((count (lambda (key sign face)
                 (let ((n (and details (gethash key details))))
                   (when (and n (> n 0)) (propertize (format "%s%d" sign n) 'face face))))))
    (string-join (delq nil (list (funcall count "added" "+" 'success) (funcall count "removed" "-" 'error))) " ")))

(defun wt--candidates ()
  "All the worktrees as rows, the current one first, then by the state of their agents."
  (let* ((buffers (wt--buffers))
         (agents (wt--agents))
         (current (wt--current-root))
         (details (wt--cache "wt-pick.json"))
         (prs (wt--cache "wt-prs.json"))
         (by-path (or (gethash "details" details) (make-hash-table :test #'equal)))
         (known (seq-keep #'wt--repo (gethash "repos" details)))
         (open (wt--projects buffers))
         (mains (mapcar (lambda (trees) (wt-tree-main (car trees))) open))
         (trees (append (apply #'append open)
                        (mapcan #'wt--worktrees (seq-remove (lambda (repo) (member (car repo) mains)) known))))
         (rank (lambda (tree)
                 (let* ((path (wt-tree-path tree)) (states (gethash path agents)))
                   (cond ((equal path current) 0)
                         ((member "wait" states) 1)
                         ((member "done" states) 2)
                         ((member "busy" states) 3)
                         ((gethash path buffers) 4)
                         ((member (wt-tree-main tree) mains) 5)
                         (t 6)))))
         (width (min 56 (apply #'max 8 (mapcar (lambda (tree) (string-width (wt--label tree))) trees))))
         (pad (lambda (text width) (truncate-string-to-width text width nil ?\s "…"))))
    (mapcar
     (lambda (tree)
       (let* ((path (wt-tree-path tree))
              (rank (funcall rank tree))
              (own (gethash path by-path))
              (row (string-join
                    (list (funcall pad (pcase rank
                                         (0 (propertize "  here" 'face 'success))
                                         (1 (propertize "! waiting" 'face 'wt-wait))
                                         (2 (propertize "✓ done" 'face 'wt-done))
                                         (3 (propertize "● working" 'face 'wt-busy))
                                         (_ ""))
                                   9)
                          (propertize (funcall pad (wt--project tree) 20) 'face 'shadow)
                          (propertize (funcall pad (wt--label tree) width)
                                      'face (if (gethash path buffers) 'bold (if (< 0 rank 4) nil 'wt-idle)))
                          (funcall pad (wt--draw-pr (gethash path prs) (wt-tree-branch tree)) 14)
                          (funcall pad (wt--draw-changes own) 11)
                          (propertize (or (and own (gethash "age" own)) "") 'face 'shadow))
                    "  ")))
         (propertize row 'consult--candidate path)))
     (seq-sort-by rank #'< trees))))

(defvar wt--saving nil)

(defun wt--save-caches ()
  "Have the tmux picker look up pull requests and changes again, for the next time."
  (unless (or (process-live-p wt--saving) (not (file-exists-p wt-picker)))
    (setq wt--saving (ignore-errors
                       (make-process :name "wt-save" :noquery t :buffer nil :command (list wt-picker "--save"))))))

;;;###autoload
(defun wt-dashboard ()
  "Pick a worktree of any repository and go to its tab.  The preview key shows its last buffer."
  (interactive)
  (require 'consult)
  (let* ((candidates (wt--candidates))
         (buffers (wt--buffers))
         (preview (consult--buffer-preview)))
    (wt--save-caches)
    (wt-switch
     (consult--read candidates
                    :prompt "Worktree: "
                    :category 'wt-worktree
                    :sort nil
                    :require-match t
                    :lookup (lambda (selected candidates &rest _)
                              (when-let* ((found (car (member selected candidates))))
                                (get-text-property 0 'consult--candidate found)))
                    :state (lambda (action root)
                             (funcall preview action
                                      (and root (eq action 'preview) (car (gethash root buffers)))))))))

(provide 'wt)

;; Local Variables:
;; byte-compile-docstring-max-column: 120
;; End:
;;; wt.el ends here
