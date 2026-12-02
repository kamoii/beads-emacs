;;; beads-vui.el --- Vui components for Beads -*- lexical-binding: t; -*-

;;; Commentary:
;; 画面に組み込めるissue一覧コンポーネント。

;;; Code:

(require 'vui)
(require 'beads-core)
(require 'beads-list)
(require 'beads-show)
(require 'beads-transient)

(defvar-local beads-vui--refresh-function nil
  "現在の一覧を更新する関数。")

(defvar-local beads-vui--last-echoed-id nil
  "直前にエコー領域へ表示したissue ID。")

(defun beads-vui--echo-truncated-id ()
  "省略されたissue IDにpointがあるとき、完全なIDを表示する。"
  (let* ((button (button-at (point)))
         (id (and button (vui-key-at)))
         (help (and button (button-get button 'help-echo)))
         (display (and button (buffer-substring-no-properties
                               (button-start button) (button-end button)))))
    (if (and (stringp id) (equal id help) (not (string-match-p (regexp-quote id) display)))
        (unless (equal id beads-vui--last-echoed-id)
          (setq beads-vui--last-echoed-id id)
          (message "%s" id))
      (setq beads-vui--last-echoed-id nil))))

(define-derived-mode beads-vui-list-mode vui-mode "Beads-Vui"
  "Major mode for a Vui Beads issue list."
  (add-hook 'post-command-hook #'beads-vui--echo-truncated-id nil t)
  (define-key beads-vui-list-mode-map (kbd "?") #'beads-vui-list-menu)
  (define-key beads-vui-list-mode-map (kbd "g") #'beads-vui-list-refresh))

(defun beads-vui-list-refresh ()
  "Refresh the current Vui issue list."
  (interactive)
  (unless (and (derived-mode-p 'beads-vui-list-mode) beads-workspace)
    (user-error "This is not a Beads Vui list"))
  (unless beads-vui--refresh-function
    (user-error "Beads Vui list is not ready"))
  (funcall beads-vui--refresh-function))

(transient-define-prefix beads-vui-list-menu ()
  "Open the command menu for a Vui Beads issue list."
  [["Current list"
    ("g" "Refresh" beads-vui-list-refresh)
    ("RET" "Open issue at point" push-button)
    ("a" "All issues" beads-list-all)
    ("O" "Open" beads-list-open)
    ("i" "In progress" beads-list-in-progress)
    ("X" "Closed" beads-list-closed)
    ("r" "Ready" beads-list-ready)
    ("b" "Blocked" beads-list-blocked)
    ("l" "Label" beads-list-label)
    ("/" "Search" beads-list-search)]
   ["Analyze"
    ("w" "Why blocked?" beads-why-blocked)
    ("t" "Triage" beads-triage)
    ("n" "Next recommendation" beads-next)
    ("p" "Plan" beads-plan)]
   ["Issue"
    ("c" "Create" beads-create)
    ("e" "Update" beads-update)
    ("C" "Claim" beads-claim)
    ("x" "Close" beads-close)
    ("R" "Reopen" beads-reopen)
    ("d" "Defer" beads-defer)
    ("u" "Undefer" beads-undefer)]
   ["Annotate"
    ("m" "Comment" beads-add-comment)
    ("A" "Add label" beads-add-label)
    ("L" "Remove label" beads-remove-label)
    ("+" "Add dependency" beads-add-dependency)
    ("-" "Remove dependency" beads-remove-dependency)]])

(vui-defcomponent beads-issue-list-table (issues on-open)
  :render
  (if (null issues)
      (vui-text "No issues")
    (vui-table
     :columns '((:header "P" :width 2 :truncate t)
                (:header "Status" :width 12)
                (:header "ID" :width 12 :truncate t)
                (:header "Title" :min-width 20 :grow t))
     :rows
     (mapcar
      (lambda (issue)
        (let ((id (beads-object-get issue 'id))
              (priority (beads-list--priority-string issue)))
          (list (vui-text priority :face (get-text-property 0 'face priority))
                (format "%s" (or (beads-object-get issue 'status) ""))
                (vui-button (format "%s" id)
                  :key id
                  :help-echo (format "%s" id)
                  :on-click (lambda () (funcall on-open id)))
                (format "%s" (or (beads-object-get issue 'title) "")))))
      issues))))

(vui-defcomponent beads-issue-list (workspace)
  :state ((issues nil) (loading t) (loaded nil) (error-message nil))
  :render
  (let* ((on-success
          (vui-async-callback (json)
            (vui-batch
             (vui-set-state :issues (beads-json-issues json))
             (vui-set-state :loaded t)
             (vui-set-state :loading nil)
             (vui-set-state :error-message nil))))
         (on-error
          (vui-async-callback (data)
            (vui-batch
             (vui-set-state :loading nil)
             (vui-set-state :error-message
                            (or (plist-get data :stderr) "Failed to load issues")))))
         (refresh
          (lambda ()
            (vui-set-state :loading t)
            (beads-br-async '("list" "--all" "--json")
                            on-success on-error workspace))))
    (vui-use-effect (workspace)
      (when (derived-mode-p 'beads-vui-list-mode)
        (setq-local beads-vui--refresh-function
                    (vui-with-async-context (funcall refresh))))
      (funcall refresh)
      nil)
    (vui-vstack
     (vui-button "Refresh" :on-click refresh)
     (when error-message (vui-text error-message :face 'error))
     (if (and loading (not loaded))
         (vui-text "Loading issues...")
       (vui-component 'beads-issue-list-table
                      :issues issues
                      :on-open (lambda (id) (beads-show id workspace)))))))

;;;###autoload
(defun beads-vui-list (&optional directory)
  "Display all issues from DIRECTORY using Vui."
  (interactive (list (when current-prefix-arg
                       (read-directory-name "Beads workspace: " nil nil t))))
  (let* ((workspace (beads-workspace-root directory))
         (name (format "*Beads Vui: %s*" workspace)))
    (with-current-buffer (get-buffer-create name)
      (unless (derived-mode-p 'beads-vui-list-mode)
        (beads-vui-list-mode))
      (setq-local beads-workspace workspace))
    (vui-mount (vui-component 'beads-issue-list :workspace workspace)
               name)
    (get-buffer name)))

(provide 'beads-vui)
;;; beads-vui.el ends here
