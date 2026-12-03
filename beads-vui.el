;;; beads-vui.el --- Vui components for Beads -*- lexical-binding: t; -*-

;;; Commentary:
;; 画面に組み込めるissue一覧コンポーネント。

;;; Code:

(require 'vui)
(require 'beads-core)
(require 'beads-list)
(require 'beads-show)
(require 'beads-transient)
(require 'iso8601)

(defface beads-vui-age-minute-face
  '((((class color) (background dark)) :foreground "#ff6b6b")
    (((class color) (background light)) :foreground "#a40000")
    (t :inherit error))
  "最近更新されたissueの表示色。" :group 'beads-ui)

(defface beads-vui-age-hour-face
  '((((class color) (background dark)) :foreground "#f5a15a")
    (((class color) (background light)) :foreground "#984800")
    (t :inherit warning))
  "時間単位の更新日時の表示色。" :group 'beads-ui)

(defface beads-vui-age-day-face
  '((((class color) (background dark)) :foreground "#d6b86d")
    (((class color) (background light)) :foreground "#795e00")
    (t :inherit warning))
  "日単位の更新日時の表示色。" :group 'beads-ui)

(defface beads-vui-age-month-face
  '((((class color) (background dark)) :foreground "#b8aa9a")
    (((class color) (background light)) :foreground "#6d5d50")
    (t :inherit shadow))
  "月単位の更新日時の表示色。" :group 'beads-ui)

(defun beads-vui--updated-age (timestamp &optional now)
  "TIMESTAMPからNOWまでの経過時間と表示faceを返す。"
  (condition-case nil
      (if (and (stringp timestamp) (not (string-empty-p timestamp)))
          (let ((seconds (max 0 (float-time
                                 (time-subtract (or now (current-time))
                                                (parse-iso8601-time-string timestamp))))))
            (cond
             ((< seconds 3600) (cons (format "%dm" (floor seconds 60)) 'beads-vui-age-minute-face))
             ((< seconds 86400) (cons (format "%dh" (floor seconds 3600)) 'beads-vui-age-hour-face))
             ((< seconds 2592000) (cons (format "%dd" (floor seconds 86400)) 'beads-vui-age-day-face))
             ((< seconds 31536000) (cons (format "%dmo" (floor seconds 2592000)) 'beads-vui-age-month-face))
             (t (cons (format "%dy" (floor seconds 31536000)) 'shadow))))
        (cons "?" 'shadow))
    (error (cons "?" 'shadow))))

(defun beads-vui--updated-time (timestamp)
  "TIMESTAMPをローカル時刻の曜日付き文字列に変換する。"
  (condition-case nil
      (when (and (stringp timestamp) (not (string-empty-p timestamp)))
        (let* ((time (parse-iso8601-time-string timestamp))
               (weekday (nth 6 (decode-time time))))
          (format "%s(%s) %s"
                  (format-time-string "%Y/%m/%d" time)
                  (aref ["日" "月" "火" "水" "木" "金" "土"] weekday)
                  (format-time-string "%H:%M:%S" time))))
    (error nil)))

(defun beads-vui--due-display (timestamp status &optional now)
  "TIMESTAMPまでの残り時間とSTATUSに応じたfaceを返す。"
  (condition-case nil
      (if (and (stringp timestamp) (not (string-empty-p timestamp)))
          (let* ((seconds (float-time (time-subtract
                                       (parse-iso8601-time-string timestamp)
                                       (or now (current-time)))))
                 (elapsed (abs seconds))
                 (unit (cond ((< elapsed 3600) 60)
                             ((< elapsed 86400) 3600)
                             (t 86400)))
                 (suffix (cond ((= unit 60) "m")
                               ((= unit 3600) "h")
                               (t "d")))
                 (face (cond ((equal status "closed") 'shadow)
                             ((< seconds 0) 'beads-vui-age-minute-face)
                             ((< seconds 86400) 'beads-vui-age-hour-face)
                             ((< seconds 604800) 'beads-vui-age-day-face)
                             (t 'shadow))))
            (cons (format "%s%d%s" (if (< seconds 0) "-" "")
                          (floor elapsed unit) suffix)
                  face))
        (cons "—" 'shadow))
    (error (cons "?" 'shadow))))

(defvar-local beads-vui--refresh-function nil
  "現在の一覧を更新する関数。")

(defvar-local beads-vui--last-echoed-id nil
  "直前にエコー領域へ表示したissue ID。")

(defvar-local beads-vui--last-echoed-time nil
  "直前にエコー領域へ表示した更新日時。")

(defun beads-vui--echo-updated-time ()
  "ポイント上の日時をエコー領域に表示する。"
  (let ((time (get-text-property (point) 'beads-updated-time)))
    (if time
        (unless (equal time beads-vui--last-echoed-time)
          (setq beads-vui--last-echoed-time time)
          (message "%s" time))
      (setq beads-vui--last-echoed-time nil))))

(defun beads-vui--open-row ()
  "現在行のissueを開く。"
  (interactive)
  (let ((button (save-excursion
                  (beginning-of-line)
                  (next-button (point) t))))
    (if (and button (< (button-start button) (line-end-position)))
        (button-activate button)
      (user-error "この行にissueはありません"))))

(defvar beads-vui--table-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'beads-vui--open-row)
    map))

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
  (add-hook 'post-command-hook #'beads-vui--echo-updated-time nil t)
  (define-key beads-vui-list-mode-map (kbd "RET") #'beads-vui--open-row)
  (define-key beads-vui-list-mode-map (kbd "?") #'beads-vui-list-menu)
  (define-key beads-vui-list-mode-map (kbd "g") #'beads-vui-list-refresh))

(dolist (key '("a" "o" "O" "X" "i" "p" "r" "b" "l" "/"
               "c" "C" "e" "x" "R"))
  (define-key beads-vui-list-mode-map (kbd key)
              (lookup-key beads-list-mode-map (kbd key))))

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
    ("RET" "Open issue at point" beads-vui--open-row)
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
    (vui-region :keymap beads-vui--table-map
     (vui-table
     :columns `((:header "P" :width 2 :grow t :truncate t)
                (:header "Status" :width 12 :grow t :truncate t)
                (:header "ID" :width 12 :grow t :truncate t)
                (:header "Title" :width ,(max 5 (- (window-body-width
                                                      (or (get-buffer-window (current-buffer) t)
                                                          (selected-window))) 44)) :grow t :truncate t)
                (:header "    Due" :width 7 :grow t :truncate t :align :right)
                (:header "   Upd" :width 6 :grow t :align :right))
     :rows
     (mapcar
      (lambda (issue)
        (let ((id (beads-object-get issue 'id))
              (priority (beads-list--priority-string issue))
              (age (beads-vui--updated-age (beads-object-get issue 'updated_at)))
              (due (beads-vui--due-display (beads-object-get issue 'due_at)
                                            (beads-object-get issue 'status)))
              (due-time (beads-vui--updated-time (beads-object-get issue 'due_at)))
              (updated-time (beads-vui--updated-time (beads-object-get issue 'updated_at))))
          (list (vui-text priority :face (get-text-property 0 'face priority))
                (format "%s" (or (beads-object-get issue 'status) ""))
                (vui-button (format "%s" id)
                  :key id
                  :no-decoration t
                  :help-echo (format "%s" id)
                  :on-click (lambda () (funcall on-open id)))
                (format "%s" (or (beads-object-get issue 'title) ""))
                (vui-text (car due) :face (cdr due)
                          :help-echo due-time :beads-updated-time due-time)
                (vui-text (car age) :face (cdr age)
                          :help-echo updated-time :beads-updated-time updated-time))))
      issues)))))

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
