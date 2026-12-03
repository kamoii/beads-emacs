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

(defun beads-vui--detail-time (timestamp)
  "TIMESTAMPをローカル時刻で表示し、変換できなければ元の値を返す。"
  (or (beads-vui--updated-time timestamp) timestamp))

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

(defun beads-vui-current-id ()
  "現在行のissue IDを返す。"
  (let ((button (save-excursion (beginning-of-line) (next-button (point) t))))
    (when (and button (< (button-start button) (line-end-position)))
      (button-get button :vui-key))))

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

(dolist (key '("c" "C" "e" "x" "R"))
  (define-key beads-vui-list-mode-map (kbd key)
              (lookup-key beads-list-mode-map (kbd key))))

(define-key beads-vui-list-mode-map (kbd "a") #'beads-vui-list-all)

(define-key beads-vui-list-mode-map (kbd "o") #'beads-vui-list-open)

(define-key beads-vui-list-mode-map (kbd "O") #'beads-vui-list-open)

(define-key beads-vui-list-mode-map (kbd "i") #'beads-vui-list-in-progress)

(define-key beads-vui-list-mode-map (kbd "p") #'beads-vui-list-in-progress)

(define-key beads-vui-list-mode-map (kbd "X") #'beads-vui-list-closed)

(define-key beads-vui-list-mode-map (kbd "r") #'beads-vui-list-ready)

(define-key beads-vui-list-mode-map (kbd "b") #'beads-vui-list-blocked)

(define-key beads-vui-list-mode-map (kbd "l") #'beads-vui-list-label)

(define-key beads-vui-list-mode-map (kbd "/") #'beads-vui-list-search)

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
    ("a" "All issues" beads-vui-list-all)
    ("O" "Open" beads-vui-list-open)
    ("i" "In progress" beads-vui-list-in-progress)
    ("X" "Closed" beads-vui-list-closed)
    ("r" "Ready" beads-vui-list-ready)
    ("b" "Blocked" beads-vui-list-blocked)
    ("l" "Label" beads-vui-list-label)
    ("/" "Search" beads-vui-list-search)]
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

(vui-defcomponent beads-issue-list-table (issues on-open &optional blocked)
  :render
  (if (null issues)
      (vui-text "No issues")
    (vui-region :keymap beads-vui--table-map
     (vui-table
     :columns `((:header "" :width 2 :truncate t)
                (:header "P" :width 2 :grow t :truncate t)
                (:header "Status" :width 12 :grow t :truncate t)
                (:header "ID" :width 12 :grow t :truncate t)
                (:header "Title" :width ,(max 5 (- (window-body-width
                                                      (or (get-buffer-window (current-buffer) t)
                                                          (selected-window))) 46)) :grow t :truncate t)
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
          (list (let* ((type (beads-show--string (beads-object-get issue 'issue_type)))
                       (icon (pcase type
                               ("bug" "B") ("feature" "F") ("task" "T")
                               ("epic" "E") ("chore" "C") (_ "-"))))
                  (vui-text icon :help-echo (format "Type: %s" (if (string-empty-p type) "unknown" type))))
                (vui-text priority :face (get-text-property 0 'face priority))
                (let* ((status (format "%s" (or (beads-object-get issue 'status) "")))
                       (blocked (or blocked (equal status "blocked")
                                    (> (string-to-number (format "%s" (or (beads-object-get issue 'blocked_by_count) 0))) 0))))
                  (if blocked (vui-text "blocked" :face 'beads-status-blocked-face) status))
                (vui-button (format "%s" id)
                  :key id
                  :no-decoration t
                  :face '(:inherit link :underline nil)
                  :help-echo (format "%s" id)
                  :on-click (lambda () (funcall on-open id)))
                (format "%s" (or (beads-object-get issue 'title) ""))
                (vui-text (car due) :face (cdr due)
                          :help-echo due-time :beads-updated-time due-time)
                (vui-text (car age) :face (cdr age)
                          :help-echo updated-time :beads-updated-time updated-time))))
      issues)))))

(defconst beads-vui--default-sort '((priority . asc) (created_at . desc) (id . asc))
  "一覧の初期ソート条件。")

(defvar-local beads-vui--filter nil)
(defvar-local beads-vui--sort beads-vui--default-sort)
(defvar-local beads-vui--set-filter nil)
(defvar-local beads-vui--set-sort nil)

(defun beads-vui--filter-text (filter)
  "FILTERの状態を表示する。"
  (let ((status (plist-get filter :status)) (text (plist-get filter :text)))
    (if (or status text)
        (string-join (delq nil (list (and status (concat "status=" status))
                                     (and text (format "text=%S" text)))) ", ")
      "all")))

(defun beads-vui--sort-text (sort)
  "SORTの状態を表示する。"
  (mapconcat (lambda (item)
               (format "%s %s" (pcase (car item)
                                 ('created_at "created") ('updated_at "updated")
                                 ('due_at "due") (_ (symbol-name (car item))))
                       (if (eq (cdr item) 'asc) "↑" "↓")))
             (if (assq 'id sort) sort (append sort '((id . asc)))) ", "))

(defun beads-vui--sort-value (issue field)
  "ISSUEのFIELDを比較可能な値に変換する。"
  (let ((value (beads-object-get issue field)))
    (cond ((memq field '(due_at created_at updated_at))
           (and (stringp value) (not (string-empty-p value))
                (ignore-errors (float-time (parse-iso8601-time-string value)))))
          ((eq field 'priority) (and (numberp value) value))
          ((and (stringp value) (not (string-empty-p value))) (downcase value)))))

(defun beads-vui--sort-before-p (a b sort)
  "AがBより前にあるかSORTに従って判定する。"
  (catch 'result
    (dolist (entry sort)
      (let ((x (beads-vui--sort-value a (car entry)))
            (y (beads-vui--sort-value b (car entry))))
        (cond ((and (null x) y) (throw 'result nil))
              ((and x (null y)) (throw 'result t))
              ((and x y (not (equal x y)))
               (let ((less (if (numberp x) (< x y) (string-lessp x y))))
                 (throw 'result (if (eq (cdr entry) 'asc) less (not less))))))))
    (string-lessp (or (beads-object-get a 'id) "")
                  (or (beads-object-get b 'id) ""))))

(defun beads-vui--filter-issues (issues filter)
  "ISSUESをFILTERで絞り込む。"
  (let ((status (plist-get filter :status)) (text (plist-get filter :text)))
    (seq-filter
     (lambda (issue)
       (and (or (null status) (equal status (beads-object-get issue 'status)))
            (or (null text)
                (seq-some (lambda (field)
                            (let ((value (beads-object-get issue field)))
                              (and (stringp value)
                                   (string-match-p (regexp-quote (downcase text))
                                                   (downcase value)))))
                          '(id title description notes design acceptance_criteria)))))
     issues)))

(defun beads-vui--set-filter-value (filter)
  "FILTERを現在の一覧に設定する。"
  (setq beads-vui--filter filter)
  (funcall beads-vui--set-filter filter))

(defun beads-vui--set-sort-value (sort)
  "SORTを現在の一覧に設定する。"
  (setq beads-vui--sort sort)
  (funcall beads-vui--set-sort sort))

(defun beads-vui-filter-status ()
  "状態による絞り込みを設定する。"
  (interactive)
  (let ((status (completing-read "Status (empty for all): "
                                 '("open" "in_progress" "blocked" "deferred" "closed") nil nil)))
    (beads-vui--set-filter-value (plist-put (copy-sequence beads-vui--filter) :status
                                           (unless (string-empty-p status) status)))))

(defun beads-vui-filter-text ()
  "本文属性に含まれる文字列で絞り込む。コメントは含まれない。"
  (interactive)
  (let ((text (read-string "Text (ID/title/description/notes/design/acceptance; empty clears): "
                           (plist-get beads-vui--filter :text))))
    (beads-vui--set-filter-value (plist-put (copy-sequence beads-vui--filter) :text
                                           (unless (string-empty-p text) text)))))

(defun beads-vui-filter-clear ()
  "絞り込みを解除する。"
  (interactive)
  (beads-vui--set-filter-value nil))

(transient-define-prefix beads-vui-filter-menu ()
  "一覧の絞り込みを編集する。"
  [["Filter"
    ("s" "Status" beads-vui-filter-status)
    ("t" "Text fields (excluding comments)" beads-vui-filter-text)
    ("c" "Clear filters" beads-vui-filter-clear)]])

(defun beads-vui-sort-add ()
  "ソート条件を末尾に追加する。"
  (interactive)
  (let* ((field (intern (completing-read "Sort field: "
                                         '("priority" "status" "id" "title" "due_at" "updated_at" "created_at") nil t)))
         (direction (intern (completing-read "Direction: " '("asc" "desc") nil t nil nil "asc"))))
    (beads-vui--set-sort-value
     (append (assq-delete-all field (copy-sequence beads-vui--sort))
             (list (cons field direction))))))

(defun beads-vui-sort-remove ()
  "ソート条件を削除する。"
  (interactive)
  (let ((field (intern (completing-read "Remove sort field: "
                                        (mapcar (lambda (x) (symbol-name (car x))) beads-vui--sort) nil t))))
    (beads-vui--set-sort-value (assq-delete-all field (copy-sequence beads-vui--sort)))))

(defun beads-vui-sort-clear ()
  "ソート条件をすべて削除する。"
  (interactive)
  (beads-vui--set-sort-value nil))

(defun beads-vui-sort-reverse ()
  "選択したソート条件の方向を切り替える。"
  (interactive)
  (let* ((field (intern (completing-read "Reverse sort field: "
                                         (mapcar (lambda (x) (symbol-name (car x))) beads-vui--sort) nil t)))
         (sort (mapcar (lambda (entry)
                         (if (eq (car entry) field)
                             (cons field (if (eq (cdr entry) 'asc) 'desc 'asc))
                           entry)) beads-vui--sort)))
    (beads-vui--set-sort-value sort)))

(defun beads-vui-sort-move-up ()
  "選択したソート条件を一つ上へ移す。"
  (interactive)
  (let* ((field (intern (completing-read "Move up sort field: "
                                         (mapcar (lambda (x) (symbol-name (car x))) beads-vui--sort) nil t)))
         (sort (copy-sequence beads-vui--sort))
         (pos (cl-position field sort :key #'car)))
    (when (and pos (> pos 0))
      (cl-rotatef (nth (1- pos) sort) (nth pos sort)))
    (beads-vui--set-sort-value sort)))

(defun beads-vui-sort-reset ()
  "既定のソート条件に戻す。"
  (interactive)
  (beads-vui--set-sort-value beads-vui--default-sort))

(transient-define-prefix beads-vui-sort-menu ()
  "一覧のソート条件を編集する。"
  [["Sort (added in priority order)"
    ("a" "Add or move field" beads-vui-sort-add)
    ("d" "Remove field" beads-vui-sort-remove)
    ("u" "Move field up" beads-vui-sort-move-up)
    ("r" "Reverse field" beads-vui-sort-reverse)
    ("c" "Clear all" beads-vui-sort-clear)
    ("0" "Reset" beads-vui-sort-reset)]])

(defvar-local beads-vui--set-view nil)
(defvar-local beads-vui--view '(all))

(defun beads-vui--view-args (view)
  "VIEWに対応するbr引数を返す。"
  (pcase (car view)
    ('all '("list" "--all" "--json"))
    ('open '("list" "--deferred" "--json"))
    ('in-progress '("list" "--status" "in_progress" "--json"))
    ('closed '("list" "--status" "closed" "--json"))
    ('ready '("ready" "--json"))
    ('blocked '("blocked" "--limit" "0" "--json"))
    ('label (list "list" "--all" "--label" (cdr view) "--json"))
    ('search (list "search" (cdr view) "--limit" "0" "--json"))))

(defun beads-vui--switch-view (kind &optional query)
  "表示をKINDとQUERYに変更する。"
  (unless beads-vui--set-view (user-error "Beads Vui list is not ready"))
  (setq beads-vui--view (cons kind query))
  (funcall beads-vui--set-view beads-vui--view))

(defun beads-vui-list-all () (interactive) (beads-vui--switch-view 'all))
(defun beads-vui-list-open () (interactive) (beads-vui--switch-view 'open))
(defun beads-vui-list-in-progress () (interactive) (beads-vui--switch-view 'in-progress))
(defun beads-vui-list-closed () (interactive) (beads-vui--switch-view 'closed))
(defun beads-vui-list-ready () (interactive) (beads-vui--switch-view 'ready))
(defun beads-vui-list-blocked () (interactive) (beads-vui--switch-view 'blocked))
(defun beads-vui-list-label ()
  (interactive)
  (beads-vui--switch-view 'label (beads-list--read-label beads-workspace)))
(defun beads-vui-list-search ()
  (interactive)
  (let ((query (read-string "Search Beads: ")))
    (when (string-empty-p query) (user-error "Search text cannot be empty"))
    (beads-vui--switch-view 'search query)))

(vui-defcomponent beads-issue-list (workspace &optional initial-view)
  :state ((issues nil) (total nil) (loading t) (loaded nil) (error-message nil)
          (view (or initial-view '(all))) (filter nil) (sort beads-vui--default-sort))
  :render
  (let* ((on-success
          (vui-async-callback (json)
            (let* ((result (beads-json-issues json))
                   (count (beads-object-get json 'total)))
              (vui-batch
               (vui-set-state :issues result)
               (vui-set-state :total (if (numberp count) count (length result)))
               (vui-set-state :loaded t)
               (vui-set-state :loading nil)
               (vui-set-state :error-message nil)))))
         (on-error
          (vui-async-callback (data)
            (vui-batch
             (vui-set-state :loading nil)
             (vui-set-state :error-message
                            (or (plist-get data :stderr) "Failed to load issues")))))
         (refresh
          (lambda ()
            (vui-set-state :loading t)
            (beads-br-async (beads-vui--view-args view)
                            on-success on-error workspace (current-buffer)))))
    (vui-use-effect (workspace view)
      (when (derived-mode-p 'beads-vui-list-mode)
        (setq-local beads-vui--refresh-function
                    (vui-with-async-context (funcall refresh))
                    beads-vui--set-view (vui-async-callback (value) (vui-set-state :view value))
                    beads-vui--set-filter (vui-async-callback (value) (vui-set-state :filter value))
                    beads-vui--set-sort (vui-async-callback (value) (vui-set-state :sort value))))
      (funcall refresh)
      nil)
    (let* ((set-filter (vui-async-callback (value) (vui-set-state :filter value)))
           (set-sort (vui-async-callback (value) (vui-set-state :sort value)))
           (filtered (beads-vui--filter-issues issues filter))
           (shown (sort (copy-sequence filtered)
                        (lambda (a b) (beads-vui--sort-before-p a b sort)))))
      (vui-vstack
       (vui-hstack :spacing 2
                   (vui-text (format "%s/%s" (if loaded (length shown) "—")
                                     (if loaded total "—")) :face 'beads-muted-face)
                   (vui-button (format "View: %s%s  Filter: %s" (car view) (if (cdr view) (format "=%s" (cdr view)) "") (beads-vui--filter-text filter))
                     :no-decoration t :face '(:inherit link :underline nil) :on-click (lambda ()
                                                 (setq-local beads-vui--filter filter
                                                             beads-vui--set-filter set-filter)
                                                 (beads-vui-filter-menu)))
                   (vui-button (concat "Sort: " (beads-vui--sort-text sort))
                     :no-decoration t :face '(:inherit link :underline nil) :on-click (lambda ()
                                                 (setq-local beads-vui--sort sort
                                                             beads-vui--set-sort set-sort)
                                                 (beads-vui-sort-menu))))
       (when error-message (vui-text error-message :face 'error))
       (if (and loading (not loaded))
           (vui-text "Loading issues...")
         (vui-component 'beads-issue-list-table
                        :issues shown :blocked (eq (car view) 'blocked)
                        :on-open (lambda (id) (beads-vui-show id workspace))))))))

;;;###autoload
(defun beads-vui-list (&optional directory kind query)
  "Display all issues from DIRECTORY using Vui."
  (interactive (list (when current-prefix-arg
                       (read-directory-name "Beads workspace: " nil nil t))))
  (let* ((workspace (beads-workspace-root directory))
         (name (format "*Beads Vui: %s*" workspace)))
    (with-current-buffer (get-buffer-create name)
      (unless (derived-mode-p 'beads-vui-list-mode)
        (beads-vui-list-mode))
      (setq-local beads-workspace workspace)
      (setq-local beads-vui--view (cons (or kind 'all) query)))
    (vui-mount (vui-component 'beads-issue-list :workspace workspace
                              :initial-view (cons (or kind 'all) query))
               name)
    (with-current-buffer name
      (beads-watch-workspace #'beads-vui-list-refresh))
    (get-buffer name)))


(defvar-local beads-vui-show--refresh-function nil
  "現在のissueを更新する関数。")

(define-derived-mode beads-vui-show-mode vui-mode "Beads-Vui-Issue"
  "Major mode for a Vui Beads issue detail buffer."
  (setq-local truncate-lines nil word-wrap t)
  (visual-line-mode 1)
  (setq-local revert-buffer-function (lambda (&rest _) (beads-vui-show-refresh))))

(dolist (key '("e" "C" "x" "R" "d" "c" "l a" "l r" "D a" "D r"))
  (define-key beads-vui-show-mode-map (kbd key)
              (lookup-key beads-show-mode-map (kbd key))))
(define-key beads-vui-show-mode-map (kbd "g") #'beads-vui-show-refresh)
(define-key beads-vui-show-mode-map (kbd "?") #'beads-vui-show-menu)

(transient-define-prefix beads-vui-show-menu ()
  "Open the command menu for a Vui issue."
  [["Current issue"
    ("g" "Refresh" beads-vui-show-refresh)
    ("e" "Update" beads-update)
    ("C" "Claim" beads-claim)
    ("x" "Close" beads-close)
    ("R" "Reopen" beads-reopen)
    ("d" "Defer" beads-defer)
    ("c" "Comment" beads-add-comment)]
   ["Labels and dependencies"
    ("l a" "Add label" beads-add-label)
    ("l r" "Remove label" beads-remove-label)
    ("D a" "Add dependency" beads-add-dependency)
    ("D r" "Remove dependency" beads-remove-dependency)]
   ["Browse"
    ("a" "All issues" beads-list-all)
    ("O" "Open" beads-list-open)
    ("i" "In progress" beads-list-in-progress)
    ("X" "Closed" beads-list-closed)
    ("r" "Ready" beads-list-ready)
    ("b" "Blocked" beads-list-blocked)
    ("/" "Search" beads-list-search)
    ("s" "Show issue" beads-vui-show)]
   ["Analyze"
    ("w" "Why blocked?" beads-why-blocked)
    ("t" "Triage" beads-triage)
    ("n" "Next recommendation" beads-next)
    ("p" "Plan" beads-plan)]])

(defun beads-vui-show-refresh ()
  "現在表示中のissueを更新する。"
  (interactive)
  (unless beads-vui-show--refresh-function
    (user-error "Beads Vui issue is not ready"))
  (funcall beads-vui-show--refresh-function))

(defun beads-vui--detail-field (label value &optional face)
  "LABELとVALUEの表示を返す。FACEは値の表示に使う。"
  (let ((value (beads-show--string value)))
    (unless (string-empty-p value)
      (vui-hstack :spacing 1
                  (vui-text (concat label ":") :face 'bold)
                  (vui-text value :face face)))))

(defun beads-vui--detail-section (heading value)
  "HEADINGとVALUEの表示を返す。"
  (let ((value (beads-show--string value)))
    (unless (string-empty-p value)
      (vui-vstack (vui-text "")
                  (vui-text heading :face 'beads-section-heading-face)
                  (vui-text value)))))

(defun beads-vui--detail-relations (heading relations on-open)
  "HEADINGとRELATIONSを表示し、選択時にON-OPENを呼ぶ。"
  (when relations
    (vui-vstack
     (vui-text "")
     (vui-text heading :face 'beads-section-heading-face)
     (mapcar
      (lambda (relation)
        (let* ((id (beads-show--string (beads-object-get relation 'id)))
               (title (beads-show--string (beads-object-get relation 'title)))
               (type (beads-show--string (beads-object-get relation 'dependency_type))))
          (vui-hstack :spacing 1
                      (vui-text "  •")
                      (vui-button (if (string-empty-p title) id (concat id "  " title))
                        :key id :no-decoration t :face '(:inherit beads-issue-id-face :underline nil)
                        :on-click (lambda () (funcall on-open id)))
                      (unless (string-empty-p type)
                        (vui-text (format "[%s]" type) :face 'beads-muted-face)))))
      relations))))

(vui-defcomponent beads-issue-detail-view (issue on-open)
  :render
  (let ((status (beads-object-get issue 'status))
        (labels (beads-object-get issue 'labels)))
    (vui-vstack
     (vui-text (beads-show--string (beads-object-get issue 'title))
               :face '(:height 1.35 :weight bold))
     (vui-text (beads-show--string (beads-object-get issue 'id))
               :face '(:inherit beads-issue-id-face :underline nil))
     (vui-text "")
     (beads-vui--detail-field "Status" status (beads-show--status-face status))
     (beads-vui--detail-field "Priority" (let ((p (beads-object-get issue 'priority)))
                                            (and p (format "P%s" p))))
     (beads-vui--detail-field "Type" (beads-object-get issue 'issue_type))
     (beads-vui--detail-field "Assignee" (beads-object-get issue 'assignee))
     (beads-vui--detail-field "Owner" (beads-object-get issue 'owner))
     (beads-vui--detail-field "Due" (beads-vui--detail-time (beads-object-get issue 'due_at)))
     (beads-vui--detail-field "Deferred until" (beads-vui--detail-time
                                                  (or (beads-object-get issue 'defer_until)
                                                      (beads-object-get issue 'deferred_until))))
     (when labels (beads-vui--detail-field "Labels" (mapconcat #'beads-show--string labels ", ")))
     (beads-vui--detail-section "Description" (beads-object-get issue 'description))
     (beads-vui--detail-section "Acceptance criteria" (beads-object-get issue 'acceptance_criteria))
     (beads-vui--detail-section "Design" (beads-object-get issue 'design))
     (beads-vui--detail-section "Notes" (beads-object-get issue 'notes))
     (beads-vui--detail-relations "Depends on" (beads-object-get issue 'dependencies) on-open)
     (beads-vui--detail-relations "Depended on by" (beads-object-get issue 'dependents) on-open)
     (when-let* ((comments (beads-object-get issue 'comments)))
       (vui-vstack (vui-text "") (vui-text "Comments" :face 'beads-section-heading-face)
                   (mapcar (lambda (comment)
                             (vui-text (format "%s  %s  %s"
                                               (or (beads-object-get comment 'author)
                                                   (beads-object-get comment 'created_by) "unknown")
                                               (or (beads-vui--detail-time (beads-object-get comment 'created_at)) "")
                                               (or (beads-object-get comment 'text)
                                                   (beads-object-get comment 'content)
                                                   (beads-object-get comment 'body) ""))))
                           comments)))
     (vui-text "")
     (vui-text "History" :face 'beads-section-heading-face)
     (beads-vui--detail-field "Created" (beads-vui--detail-time (beads-object-get issue 'created_at)))
     (beads-vui--detail-field "Updated" (beads-vui--detail-time (beads-object-get issue 'updated_at)))
     (beads-vui--detail-field "Closed" (beads-vui--detail-time (beads-object-get issue 'closed_at))))))

(vui-defcomponent beads-issue-detail (workspace id)
  :state ((issue nil) (loaded nil) (error-message nil))
  :render
  (let* ((on-success
          (vui-async-callback (json)
            (let ((issues (beads-json-issues json)))
              (if issues
                  (progn
                    (when (derived-mode-p 'beads-vui-show-mode)
                      (setq-local beads-show-issue (car issues)))
                    (vui-batch (vui-set-state :issue (car issues))
                               (vui-set-state :loaded t)
                               (vui-set-state :error-message nil)))
                (vui-set-state :error-message "Show returned no issue")))))
         (on-error
          (vui-async-callback (data)
            (vui-set-state :error-message (or (plist-get data :stderr) "Failed to load issue"))))
         (refresh (lambda () (beads-br-async (list "show" id "--json")
                                             on-success on-error workspace))))
    (vui-use-effect (workspace id)
      (when (derived-mode-p 'beads-vui-show-mode)
        (setq-local beads-vui-show--refresh-function
                    (vui-with-async-context (funcall refresh))))
      (funcall refresh)
      nil)
    (vui-vstack
     (when error-message (vui-text error-message :face 'error))
     (if loaded
         (vui-component 'beads-issue-detail-view :issue issue
                        :on-open (lambda (other-id) (beads-vui-show other-id workspace)))
       (vui-text (format "Loading issue %s..." id))))))

;;;###autoload
(defun beads-vui-show (id &optional workspace)
  "Display issue ID from WORKSPACE in a Vui buffer."
  (interactive (let ((root (beads-workspace-root)))
                 (list (beads-show--read-id root) root)))
  (when (string-empty-p id) (user-error "Issue ID cannot be empty"))
  (let* ((root (if workspace
                   (let ((beads-workspace nil)) (beads-workspace-root workspace))
                 (beads-workspace-root)))
         (buffer (or (seq-find (lambda (candidate)
                                 (with-current-buffer candidate
                                   (and (derived-mode-p 'beads-vui-show-mode)
                                        (equal beads-workspace root)
                                        (equal beads-show-id id))))
                               (buffer-list))
                     (generate-new-buffer (format "*Beads Vui issue* %s <%s>" id root)))))
    (with-current-buffer buffer
      (if (derived-mode-p 'beads-vui-show-mode)
          (beads-vui-show-refresh)
        (beads-vui-show-mode)
        (setq-local beads-workspace root beads-show-id id beads-show-issue nil)
        (vui-mount (vui-component 'beads-issue-detail :workspace root :id id)
                   (buffer-name buffer) t)
        (beads-watch-workspace #'beads-vui-show-refresh)))
    (pop-to-buffer buffer)
    buffer))

(provide 'beads-vui)
;;; beads-vui.el ends here
