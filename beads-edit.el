;;; beads-edit.el --- Edit Beads issues through bd  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dave Beckett
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Author: Dave Beckett <dave@dajobe.org>

;;; Commentary:

;; Guarded minibuffer workflows for mutating Beads issues.  Every command is
;; represented as an argv list and sent directly to `bd'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'org)
(require 'iso8601)
(require 'parse-time)
(require 'beads-core)

(defvar org-time-was-given nil)
(defvar org-read-date-final-answer nil)

(declare-function beads-list-refresh "beads-list" ())
(declare-function beads-show-refresh "beads-show" ())
(declare-function beads-triage-refresh "beads-triage" ())
(declare-function vui-key-at "vui" (&optional pos))
(declare-function beads-issue-list-current-id "beads-ui" ())
(declare-function beads-issue-list-refresh "beads-ui" ())
(declare-function beads-issue-show-refresh "beads-ui" ())

(defcustom beads-edit-default-due-time "17:00"
  "日付だけで締切を入力した場合に使うローカル時刻。"
  :type 'string
  :group 'beads)

(defun beads-edit--due-value (value)
  "締切VALUEが日付のみなら既定のローカル時刻を補う。"
  (if (not (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" value))
      value
    (unless (and (string-match "\\`\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)\\'"
                               beads-edit-default-due-time)
                 (< (string-to-number (match-string 1 beads-edit-default-due-time)) 24)
                 (< (string-to-number (match-string 2 beads-edit-default-due-time)) 60))
      (user-error "Invalid beads-edit-default-due-time: %s" beads-edit-default-due-time))
    (let* ((hour (string-to-number (match-string 1 beads-edit-default-due-time)))
           (minute (string-to-number (match-string 2 beads-edit-default-due-time)))
           (year (string-to-number (substring value 0 4)))
           (month (string-to-number (substring value 5 7)))
           (day (string-to-number (substring value 8 10)))
           (time (encode-time 0 minute hour day month year)))
      (unless (equal (format-time-string "%Y-%m-%d %H:%M" time)
                     (concat value " " beads-edit-default-due-time))
        (user-error "Invalid local due date or time: %s %s"
                    value beads-edit-default-due-time))
      (format-time-string "%Y-%m-%dT%H:%M:%S%:z" time))))

(defun beads-edit--read-due (&optional current)
  "Org形式で締切を読み、CURRENTがあれば初期値に使う。"
  (let* ((org-time-was-given nil)
         (org-read-date-final-answer nil)
         (calendar-split-width-threshold nil)
         (display-buffer-alist
          (cons `(,(concat "\\`" (regexp-quote calendar-buffer) "\\'")
                  (display-buffer-in-side-window)
                  (side . bottom))
                display-buffer-alist))
         (existing (and (stringp current) (not (string-empty-p current))
                        (ignore-errors (parse-iso8601-time-string current))))
         (value (org-read-date nil nil nil "Due:" existing)))
    (cond
     ((and existing (stringp org-read-date-final-answer)
           (string-empty-p (string-trim org-read-date-final-answer))) current)
     ((string-match "\\`\\([0-9-]+\\) \\([0-9][0-9]:[0-9][0-9]\\)\\'" value)
      (let ((beads-edit-default-due-time (match-string 2 value)))
        (beads-edit--due-value (match-string 1 value))))
     (t (beads-edit--due-value value)))))

(defconst beads-edit-priorities '("0" "1" "2" "3" "4")
  "Priority values accepted by bd.")

(defconst beads-edit-types
  '("task" "bug" "feature" "epic" "chore" "decision" "spike" "story" "milestone")
  "Common Beads issue types.")

(defconst beads-edit-statuses
  '("open" "in_progress" "blocked" "deferred")
  "Non-terminal Beads statuses accepted by `bd update'.")

(defconst beads-edit-dependency-types
  '("blocks" "tracks" "related" "parent-child" "discovered-from" "until"
    "caused-by" "validates" "relates-to" "supersedes")
  "Common Beads dependency types.")

(defun beads-edit--workspace (&optional workspace)
  "Return the active root, preferring explicit WORKSPACE."
  (beads-workspace-root (or workspace beads-workspace)))

(defun beads-edit--known-issues (workspace)
  "Return known issue objects in WORKSPACE."
  (beads-json-issues (beads-br-sync '("list" "--all" "--json") workspace)))

(defun beads-edit--issue-candidates (workspace)
  "Return completion candidates for issue IDs in WORKSPACE."
  (mapcar
   (lambda (issue)
     (let ((id (format "%s" (beads-object-get issue 'id)))
           (title (beads-object-get issue 'title "")))
       (cons (format "%s  %s" id title) id)))
   (beads-edit--known-issues workspace)))

(defun beads-edit--read-id (prompt workspace &optional omit-id)
  "Read an issue ID using PROMPT in WORKSPACE, omitting OMIT-ID."
  (let* ((candidates
          (seq-remove (lambda (candidate)
                        (equal (cdr candidate) omit-id))
                      (beads-edit--issue-candidates workspace)))
         (choice (completing-read prompt candidates nil nil)))
    (or (cdr (assoc choice candidates)) choice)))

(defun beads-edit-current-id (&optional prompt workspace)
  "Return the current issue ID, or ask using PROMPT in WORKSPACE."
  (or (and (boundp 'beads-show-id) beads-show-id)
      (and (derived-mode-p 'beads-issue-list-mode)
           (fboundp 'beads-issue-list-current-id) (beads-issue-list-current-id))
      (and (derived-mode-p 'tabulated-list-mode)
           (tabulated-list-get-id))
      (beads-edit--read-id (or prompt "Issue: ")
                           (beads-edit--workspace workspace))))

(defun beads-edit--refresh-workspace (workspace)
  "Refresh live Beads UI buffers belonging to WORKSPACE."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (bound-and-true-p beads-workspace)
                   (equal (file-truename beads-workspace)
                          (file-truename workspace)))
          (cond
           ((derived-mode-p 'beads-list-mode) (beads-list-refresh))
           ((derived-mode-p 'beads-issue-list-mode) (beads-issue-list-refresh))
           ((derived-mode-p 'beads-issue-show-mode) (beads-issue-show-refresh))
           ((derived-mode-p 'beads-show-mode) (beads-show-refresh))
           ((derived-mode-p 'beads-triage-mode) (beads-triage-refresh))))))))

(defun beads-edit--error-message (data)
  "Return a concise message for command error DATA."
  (string-trim
   (or (plist-get data :stderr)
       (plist-get data :message)
       (format "%s" data))))

(defun beads-edit--mutate (arguments workspace action &optional callback)
  "Run bd ARGUMENTS in WORKSPACE and report ACTION.

Call CALLBACK with decoded JSON after success, then refresh matching UI
buffers."
  (let ((origin (current-buffer)))
    (message "%s..." action)
    (beads-br-async
     arguments
     (lambda (json)
       (message "%s" action)
       (when callback (funcall callback json))
       (beads-edit--refresh-workspace workspace))
     (lambda (data)
       (message "%s failed: %s" action (beads-edit--error-message data)))
     workspace origin)))

(defun beads-edit--read-choice (prompt choices &optional default)
  "Read one of CHOICES with PROMPT and optional DEFAULT."
  (completing-read prompt choices nil t nil nil default))

(defun beads-edit--read-issue (id workspace)
  "Read issue ID synchronously from WORKSPACE."
  (car (beads-json-issues
        (beads-br-sync (list "show" id "--json") workspace))))

(defvar-local beads-notes--id nil)
(defvar-local beads-notes--workspace nil)
(defvar-local beads-notes--original nil)
(defvar-local beads-notes--updated-at nil)

(defun beads-notes-save ()
  "現在のバッファをissueのnotesに保存する。"
  (interactive)
  (let* ((notes (buffer-substring-no-properties (point-min) (point-max)))
         (original (or beads-notes--original ""))
         (destructive (and (not (string-empty-p original))
                           (or (string-empty-p notes)
                               (< (* 2 (length notes)) (length original))))))
    (if (equal notes original)
        (quit-window t)
      (when (and destructive
                 (not (y-or-n-p "Notesを大幅に短縮または削除します。保存しますか? ")))
        (user-error "Notesの保存を取り消しました"))
      ;; bdには更新日時を条件にする原子的な更新がない。
      ;; 取得と更新の間の変更は検出できない。
      (let ((current (beads-edit--read-issue beads-notes--id beads-notes--workspace)))
        (unless (equal (beads-object-get current 'updated_at) beads-notes--updated-at)
          (user-error "Issueが更新されました。notesを確認してから再編集してください")))
      (beads-br-sync (list "update" beads-notes--id "--notes" notes "--json")
                     beads-notes--workspace)
      (let ((workspace beads-notes--workspace))
        (set-buffer-modified-p nil)
        (quit-window t)
        (beads-edit--refresh-workspace workspace)
        (message "Notesを保存しました")))))

(defun beads-notes-abort ()
  "変更を保存せずにnotes編集を終了する。"
  (interactive)
  (when (and (buffer-modified-p)
             (not (y-or-n-p "Notesの変更を破棄しますか? ")))
    (user-error "Notesの編集を続けます"))
  (set-buffer-modified-p nil)
  (quit-window t))

;;;###autoload
(defun beads-edit-notes (&optional id workspace)
  "WORKSPACEのissue IDのnotesをOrgバッファで編集する。"
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Edit notes: " workspace)))
         (existing (seq-find (lambda (buffer)
                               (with-current-buffer buffer
                                 (and (equal beads-notes--id id)
                                      (equal beads-notes--workspace workspace))))
                             (buffer-list))))
    (if existing
        (pop-to-buffer existing)
      (let* ((issue (beads-edit--read-issue id workspace))
             (updated (beads-object-get issue 'updated_at))
             (notes (or (beads-object-get issue 'notes) "")))
        (unless (and issue (stringp updated) (stringp notes))
          (user-error "Issueのnotesまたは更新日時を取得できません"))
        (let ((buffer (generate-new-buffer (format "*Beads notes: %s <%s>*" id workspace))))
          (with-current-buffer buffer
            (org-mode)
            (use-local-map (copy-keymap (current-local-map)))
            (setq-local beads-notes--id id beads-notes--workspace workspace
                        beads-notes--updated-at updated beads-notes--original notes
                        header-line-format "C-c C-c / C-x C-s: 保存   C-c C-k: 中止")
            (insert notes)
            (set-buffer-modified-p nil)
            (local-set-key [remap save-buffer] #'beads-notes-save)
            (local-set-key (kbd "C-c C-c") #'beads-notes-save)
            (local-set-key (kbd "C-c C-k") #'beads-notes-abort))
          (pop-to-buffer buffer))))))

;;;###autoload
(defun beads-create (&optional workspace parent)
  "Create a Beads issue in WORKSPACE, optionally under PARENT."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (parent-issue (and parent (beads-edit--read-issue parent workspace)))
         (parent-title (and parent-issue (beads-object-get parent-issue 'title)))
         (title (string-trim (read-string (if parent
                                              (format "Title (child of %s%s): " parent
                                                      (if (and (stringp parent-title)
                                                               (not (string-empty-p parent-title)))
                                                          (concat " " parent-title) ""))
                                            "Title: "))))
         (type (beads-edit--read-choice "Type: " beads-edit-types "task"))
         (priority (beads-edit--read-choice
                    "Priority (0 highest): " beads-edit-priorities "2"))
         (description (read-string "Description (optional): "))
         (due (if (y-or-n-p "Set a due date? ")
                  (beads-edit--read-due) ""))
         (arguments (append (list "create" title "--type" type
                                  "--priority" priority)
                            (when parent (list "--parent" parent))
                            (unless (string-empty-p description)
                              (list "--description" description))
                            (unless (string-empty-p due)
                              (list "--due" due))
                            '("--json"))))
    (when (string-empty-p title)
      (user-error "Title cannot be empty"))
    (beads-edit--mutate
     arguments workspace "Created issue"
     (lambda (json)
       (let* ((issues (ignore-errors (beads-json-issues json)))
              (id (and issues (beads-object-get (car issues) 'id))))
         (when id (message "Created issue %s" id)))))))

;;;###autoload
(defun beads-create-child (&optional parent workspace)
  "Create a child of PARENT in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (parent (or parent (beads-edit-current-id "Parent issue: " workspace))))
    (when (or (not (stringp parent)) (string-empty-p (string-trim parent)))
      (user-error "Parent issue cannot be empty"))
    (beads-create workspace parent)))

;;;###autoload
(defun beads-update (&optional id workspace)
  "Update a field on issue ID in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Update issue: " workspace)))
         (issue (beads-edit--read-issue id workspace))
         (field (beads-edit--read-choice
                 "Field: "
                 '("title" "description" "status" "priority" "type"
                   "assignee" "due" "clear due" "estimate")))
         (current (beads-object-get
                   issue (pcase field
                           ("type" 'issue_type)
                           ("due" 'due_at)
                           (_ field))
                   ""))
         (value
          (pcase field
            ("status" (beads-edit--read-choice
                       "Status: " beads-edit-statuses (format "%s" current)))
            ("priority" (beads-edit--read-choice
                         "Priority: " beads-edit-priorities
                         (format "%s" current)))
            ("type" (beads-edit--read-choice
                     "Type: " beads-edit-types (format "%s" current)))
            ("due" (beads-edit--read-due current))
            ("clear due" "")
            (_ (read-string (format "%s: " (capitalize field))
                            (format "%s" current)))))
         (flag (pcase field
                 ("type" "--type")
                 ("clear due" "--due")
                 (_ (concat "--" field)))))
    (beads-edit--mutate (list "update" id flag value "--json")
                        workspace (format "Updated %s" id))))

;;;###autoload
(defun beads-claim (&optional id workspace)
  "Atomically claim issue ID in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Claim issue: " workspace))))
    (beads-edit--mutate (list "update" id "--claim" "--json")
                        workspace (format "Claimed %s" id))))

;;;###autoload
(defun beads-close (&optional id workspace)
  "Close issue ID in WORKSPACE after confirmation."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Close issue: " workspace)))
         (reason (string-trim (read-string "Close reason: "))))
    (unless (y-or-n-p (format "Close %s? " id))
      (user-error "Close cancelled"))
    (beads-edit--mutate
     (append (list "close" id)
             (unless (string-empty-p reason) (list "--reason" reason))
             '("--json"))
     workspace (format "Closed %s" id))))

;;;###autoload
(defun beads-reopen (&optional id workspace)
  "Reopen issue ID in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Reopen issue: " workspace)))
         (reason (string-trim (read-string "Reopen reason (optional): "))))
    (beads-edit--mutate
     (append (list "reopen" id)
             (unless (string-empty-p reason) (list "--reason" reason))
             '("--json"))
     workspace (format "Reopened %s" id))))

;;;###autoload
(defun beads-defer (&optional id workspace)
  "Defer issue ID until a date or relative time in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Defer issue: " workspace)))
         (until (string-trim
                 (read-string "Defer until (date, tomorrow, +1w): "))))
    (when (string-empty-p until)
      (user-error "A defer time is required"))
    (beads-edit--mutate (list "defer" id "--until" until "--json")
                        workspace (format "Deferred %s" id))))

;;;###autoload
(defun beads-undefer (&optional id workspace)
  "Remove the defer date from issue ID in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Undefer issue: " workspace))))
    (beads-edit--mutate (list "undefer" id "--json")
                        workspace (format "Undeferred %s" id))))

;;;###autoload
(defun beads-add-comment (&optional id workspace)
  "Add a comment to issue ID in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Comment on issue: " workspace)))
         (text (string-trim (read-string "Comment: "))))
    (when (string-empty-p text)
      (user-error "Comment cannot be empty"))
    (beads-edit--mutate
     (list "comments" "add" id text "--json")
     workspace (format "Commented on %s" id))))

(defun beads-edit--labels (workspace)
  "Return label names known in WORKSPACE."
  (let ((json (beads-br-sync '("label" "list-all" "--json") workspace)))
    (delete-dups
     (delq nil
           (mapcar (lambda (item)
                     (cond
                      ((stringp item) item)
                      ((listp item)
                       (or (beads-object-get item 'label)
                           (beads-object-get item 'name)))
                      (t nil)))
                   (or (beads-object-get json 'labels) json))))))

;;;###autoload
(defun beads-add-label (&optional id workspace)
  "Add a label to issue ID in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Label issue: " workspace)))
         (label (completing-read "Add label: "
                                 (beads-edit--labels workspace) nil nil)))
    (when (string-empty-p label)
      (user-error "Label cannot be empty"))
    (beads-edit--mutate
     (list "label" "add" id label "--json")
     workspace (format "Added label to %s" id))))

;;;###autoload
(defun beads-remove-label (&optional id workspace)
  "Remove a label from issue ID in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Unlabel issue: " workspace)))
         (issue (beads-edit--read-issue id workspace))
         (labels (beads-object-get issue 'labels))
         (label (completing-read "Remove label: " labels nil t)))
    (beads-edit--mutate
     (list "label" "remove" id label "--json")
     workspace (format "Removed label from %s" id))))

;;;###autoload
(defun beads-add-dependency (&optional id workspace)
  "Make issue ID depend on another issue in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Issue: " workspace)))
         (target (beads-edit--read-id "Depends on: " workspace id))
         (type (beads-edit--read-choice
                "Dependency type: " beads-edit-dependency-types "blocks")))
    (beads-edit--mutate
     (list "dep" "add" id target "--type" type "--json")
     workspace (format "Added dependency to %s" id))))

;;;###autoload
(defun beads-remove-dependency (&optional id workspace)
  "Remove one dependency from issue ID in WORKSPACE."
  (interactive)
  (let* ((workspace (beads-edit--workspace workspace))
         (id (or id (beads-edit-current-id "Issue: " workspace)))
         (issue (beads-edit--read-issue id workspace))
         (relations (beads-object-get issue 'dependencies))
         (candidates
          (mapcar (lambda (relation)
                    (let ((other (format "%s" (beads-object-get relation 'id)))
                          (title (beads-object-get relation 'title "")))
                      (cons (format "%s  %s" other title) other)))
                  relations))
         (choice (completing-read "Remove dependency: "
                                  candidates nil t))
         (target (cdr (assoc choice candidates))))
    (unless target
      (user-error "Issue %s has no selectable dependency" id))
    (when (y-or-n-p (format "Remove dependency %s -> %s? " id target))
      (beads-edit--mutate (list "dep" "remove" id target "--json")
                          workspace (format "Removed dependency from %s" id)))))

(provide 'beads-edit)
;;; beads-edit.el ends here
